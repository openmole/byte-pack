package bytepack

import bytepack.Pack.*

/*
 * Copyright (C) 2024 Romain Reuillon
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU Affero General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Affero General Public License for more details.
 *
 * You should have received a copy of the GNU Affero General Public License
 * along with this program.  If not, see <http://www.gnu.org/licenses/>.
 */

object PackMacro:
  import scala.annotation.experimental
  import scala.quoted.*
  import scala.deriving.*

  inline def fields[T]: Map[String, Int] = ${ fieldsImpl[T] }

   // because .typeArgs is @experimental
  def fieldsImpl[T](using quotes: Quotes, tpe: Type[T]): Expr[Map[String, Int]] =
    import quotes.reflect.*
    val typ = TypeRepr.of[T]
    val sym = typ.typeSymbol
    val typeArgs = typ.typeArgs

    val comp = sym.companionClass
    val mod = Ref(sym.companionModule)
    val names = sym.caseFields.zipWithIndex.map((f, i) => f.name -> i) //if p.flags.is(Flags.HasDefault)

    val namesExpr =
      Expr.ofSeq(names.map(Expr(_)))

    '{ $namesExpr.toMap }


  class MkFieldIndex[From]:
    transparent inline def apply[To](inline lambda: From => To): FieldIndex = ${ fieldIndexImpl[From, To]('{lambda}) }


  def fieldIndexImpl[F, T](f: Expr[F => T])(using quotes: Quotes, tpef: Type[F]): Expr[FieldIndex] =
    // val term = f.show
    import quotes.*
    import quotes.reflect.*


    def recur(tree: Tree, selects: List[String]): List[String] = tree match
      case Ident(_) if selects.nonEmpty => selects
      case s @ Select(qual, name) => recur(qual, name :: selects)
      case Inlined(_, _, t) => recur(t, selects)
      case DefDef(_, _, _, Some(t)) => recur(t, selects)
      case Block(l, _) => l.flatMap(t => recur(t, selects))
      case _ => List()

    val selects = recur(f.asTerm, List())

    val parts = fieldIndex(TypeRepr.of[F], selects, List())

    if parts.isEmpty then report.errorAndAbort(s"Improper expression, you should only provide a path to a field here")
    else
      val total = sumExpr(parts.map(_._1))
      parts.last._2 match
        case Some(bit) => '{ FieldIndex.BooleanIndex($total, $bit) }
        case None => '{ FieldIndex.Simple($total) }

  class MkAccessorField[From]:
    transparent inline def apply[To](inline lambda: From => To): Accessor[From, To] = ${ modifyFieldImpl[From, To]('{ lambda }) }

  def modifyFieldImpl[F, T](f: Expr[F => T])(using quotes: Quotes, tpef: Type[F], tpeT: Type[T]): Expr[Accessor[F, T]] =
    import quotes.*
    import quotes.reflect.*

    if TypeRepr.of[T] =:= TypeRepr.of[Boolean] then
      '{
        val index = Pack.indexOf[F]($f)

        new Accessor[F, T]:
          def set(t: T): Mutation[F] = Mutation:
            (b: Array[Byte]) =>
              index match
                case FieldIndex.BooleanIndex(offset, bit) =>
                  val mask = (1 << bit).toByte
                  if t.asInstanceOf[Boolean] 
                  then b(offset) = (b(offset) | mask).toByte
                  else b(offset) = (b(offset) & ~mask).toByte
                case FieldIndex.Simple(_) => throw new IllegalStateException(s"Boolean field should have a boolean index")
          def get: Get[F, T] = Get:
            b =>
              index match
                case FieldIndex.BooleanIndex(offset, bit) => ((b.toIArray(offset) & (1 << bit)) != 0).asInstanceOf[T]
                case FieldIndex.Simple(_) => throw new IllegalStateException(s"Boolean field should have a boolean index")
          def modify(f: T => T): Mutation[F] = Mutation:
            (b: Array[Byte]) =>
              index match
                case FieldIndex.BooleanIndex(offset, bit) =>
                  val mask = (1 << bit).toByte
                  val current = ((b(offset) & (1 << bit)) != 0).asInstanceOf[T]
                  if f(current).asInstanceOf[Boolean] then b(offset) = (b(offset) | mask).toByte
                  else b(offset) = (b(offset) & ~mask).toByte
                case FieldIndex.Simple(_) => throw new IllegalStateException(s"Boolean field should have a boolean index")
      }
    else
      val packT =
        Expr.summon[Pack[T]] match
          case Some(p) => p
          case None => report.errorAndAbort(s"Not found Pack for type ${tpeT}", f.asTerm.pos)

      '{
        given packTValue: Pack[T] = ${packT}
        val index = Pack.indexOf[F]($f) match
          case FieldIndex.Simple(offset) => offset
          case FieldIndex.BooleanIndex(_, _) => throw new IllegalStateException(s"Non boolean field should have a simple index")
        val packer = Pack.pack[T]

        new Accessor[F, T]:
          def set(t: T): Mutation[F] = Mutation:
            val packedT = packer(t).toIArray
            (b: Array[Byte]) => System.arraycopy(packedT, 0, b, index, packTValue.size)
          def get: Get[F, T] = Get:
            b => packTValue.unpack(index, b.toIArray)
          def modify(f: T => T): Mutation[F] = Mutation:
            (b: Array[Byte]) =>
              val unpackT = packTValue.unpack(index, IArray.unsafeFromArray(b))
              val packedT = packer(f(unpackT)).unsafeArray
              System.arraycopy(packedT, 0, b, index, packTValue.size)

      }

  def fieldIndex(using quotes: Quotes)(tpe: quotes.reflect.TypeRepr, fieldNames: List[String], acc: List[(Expr[Int], Option[Expr[Int]])]): List[(Expr[Int], Option[Expr[Int]])] =
    import quotes.*
    import quotes.reflect.*

    fieldNames match
      case Nil => acc.reverse
      case fieldName :: tail =>
        val code = fieldOffsetParts(tpe, fieldName)
        val fieldType = getFieldType(tpe, fieldName)
        fieldIndex(fieldType, tail, code :: acc)

  def getFieldType(using quotes: Quotes)(fromType: quotes.reflect.TypeRepr, fieldName: String): quotes.reflect.TypeRepr =
    import quotes.*
    import quotes.reflect.*
    def getClassSymbol(tpe: TypeRepr): Symbol = tpe.classSymbol match
      case Some(sym) => sym
      case None => report.errorAndAbort(s"${tpe} is not a concrete type")

    // We need to do this to support tuples, because even though they conform as case classes in other respects,
    // for some reason their field names (_1, _2, etc) have a space at the end, ie `_1 `.
    def getTrimmedFieldSymbol(fromTypeSymbol: Symbol): Symbol =
      fromTypeSymbol.memberFields.find(_.name.trim == fieldName).getOrElse(Symbol.noSymbol)

    object FieldType:
      def unapply(fieldSymbol: Symbol): Option[TypeRepr] = fieldSymbol match
        case sym if sym.isNoSymbol => None
        case sym =>
          sym.tree match
            case ValDef(_, typeTree, _) => Some(typeTree.tpe)
            case _ => None

    def swapWithSuppliedType(fromType: TypeRepr, possiblyContainsTypeArgs: TypeRepr): TypeRepr =
      val declared = getDeclaredTypeArgs(fromType)
      val supplied = getSuppliedTypeArgs(fromType)
      val swapDict = declared.view.map(_.name).zip(supplied).toMap

      def swapInto(candidate: TypeRepr): TypeRepr =
        candidate match
          case AppliedType(typeCons, args) => swapInto(typeCons).appliedTo(args.map(swapInto))
          case leafType => swapDict.getOrElse(leafType.typeSymbol.name, leafType)

      swapInto(possiblyContainsTypeArgs)

    def getDeclaredTypeArgs(classType: TypeRepr): List[Symbol] =
      classType.classSymbol.map(_.primaryConstructor.paramSymss) match
        case Some(typeParamList :: _) if typeParamList.exists(_.isTypeParam) => typeParamList
        case _ => Nil

    def getSuppliedTypeArgs(fromType: TypeRepr): List[TypeRepr] =
      fromType match
        case AppliedType(_, argTypeReprs) => argTypeReprs
        case _ => Nil

    val fromTypeSymbol = getClassSymbol(fromType)
    getTrimmedFieldSymbol(fromTypeSymbol) match
      case FieldType(possiblyTypeArg) => swapWithSuppliedType(fromType, possiblyTypeArg)
      case _ => report.errorAndAbort(s"Couldn't find field type ${fromType.show} $fieldName)")

  def isBoolean(using quotes: Quotes)(t: quotes.reflect.TypeRepr): Boolean =
    import quotes.reflect.*
    t =:= TypeRepr.of[Boolean]

  def summonPack(using quotes: Quotes)(t: quotes.reflect.TypeRepr): Expr[Pack[?]] =
    import quotes.reflect.*
    t.asType match
      case '[f] =>
        Expr.summon[Pack[f]] match
          case Some(p) => p.asExprOf[Pack[?]]
          case None => report.errorAndAbort(s"Cannot find an instance of Pack[${t.show}]")

  def sumExpr(using quotes: Quotes)(exprs: List[Expr[Int]]): Expr[Int] =
    exprs.foldLeft(Expr(0): Expr[Int])((acc, e) => '{ $acc + $e })

  def fieldOffsetParts(using quotes: Quotes)(tpe: quotes.reflect.TypeRepr, fieldName: String): (Expr[Int], Option[Expr[Int]]) =
    import quotes.reflect.*
    val names = tpe.typeSymbol.caseFields.map(_.name.trim)
    val i = names.indexOf(fieldName.trim)
    if i < 0 then report.errorAndAbort(s"No field named ${fieldName} found in case class ${tpe}")
    val fieldTypes = names.map(n => getFieldType(tpe, n))
    val nonBool = fieldTypes.zipWithIndex.collect { case (ft, k) if !isBoolean(ft) => (k, ft) }
    val sizeExprs = nonBool.map { case (_, ft) =>
      val pack = summonPack(ft)
      '{ $pack.size }: Expr[Int]
    }
    if isBoolean(fieldTypes(i)) then
      val q = fieldTypes.take(i).count(isBoolean)
      ('{ ${ sumExpr(sizeExprs) } + ${ Expr(q / 8) } }, Some(Expr(q % 8)))
    else
      (sumExpr(sizeExprs.take(nonBool.indexWhere(_._1 == i))), None)

  def fieldOffsetExpr(using quotes: Quotes)(tpe: quotes.reflect.TypeRepr, fieldName: String): Expr[FieldIndex] =
    val (offset, bit) = fieldOffsetParts(tpe, fieldName)
    bit match
      case Some(b) => '{ FieldIndex.BooleanIndex($offset, $b) }
      case None => '{ FieldIndex.Simple($offset) }

  def derivedImpl[T](using quotes: Quotes, tpe: Type[T])(m: Expr[Mirror.ProductOf[T]]): Expr[PackProduct[T]] =
    import quotes.reflect.*

    val tpeT = TypeRepr.of[T]
    val fieldNames = tpeT.typeSymbol.caseFields.map(_.name.trim)
    val fieldTypes = fieldNames.map(getFieldType(tpeT, _))
    val boolIndices = fieldTypes.zipWithIndex.collect { case (ft, i) if isBoolean(ft) => i }
    val nonBool = fieldTypes.zipWithIndex.collect { case (ft, i) if !isBoolean(ft) => (i, ft) }
    val packs = nonBool.map { case (_, ft) => summonPack(ft) }
    val sizeExprs = packs.map(p => '{ $p.size }: Expr[Int])
    val nonBoolSizeExpr = sumExpr(sizeExprs)
    val boolByteSize = (boolIndices.size + 7) / 8

    val indexExprs = fieldNames.map(n => fieldOffsetExpr(tpeT, n))

    def packStmt(e: Expr[T], b: Expr[java.nio.ByteBuffer], field: Int, pack: Expr[Pack[?]]): Expr[Unit] =
      '{ $pack.asInstanceOf[Pack[Any]].pack($e.asInstanceOf[Product].productElement(${ Expr(field) }), $b) }

    def packBody(e: Expr[T], b: Expr[java.nio.ByteBuffer]): Expr[Unit] =
      val stmts = nonBool.zip(packs).map { case ((field, _), pack) => packStmt(e, b, field, pack) }
      val boolStmt: Expr[Unit] =
        if boolIndices.isEmpty then '{ () }
        else
          '{
            val arr = new Array[Byte](${ Expr(boolByteSize) })
            val p = $e.asInstanceOf[Product]
            val fields = ${ Expr.ofSeq(boolIndices.map(Expr(_))) }
            var q = 0
            while q < fields.length do
              if p.productElement(fields(q)).asInstanceOf[Boolean] then
                arr(q / 8) = (arr(q / 8) | (1 << (q % 8))).toByte
              q = q + 1
            $b.put(arr)
          }
      Expr.block(stmts :+ boolStmt, '{ () })

    def valuesBody(index: Expr[Int], b: Expr[IArray[Byte]]): Expr[Array[Any]] =
      val values = fieldTypes.zipWithIndex.map { case (ft, i) =>
        if isBoolean(ft) then
          val q = boolIndices.indexOf(i)
          '{ ($b($index + $nonBoolSizeExpr + ${ Expr(q / 8) }) & ${ Expr(1 << (q % 8)) }) != 0 }.asExprOf[Any]
        else
          val p = nonBool.indexWhere(_._1 == i)
          '{ ${ packs(p) }.asInstanceOf[Pack[Any]].unpack($index + ${ sumExpr(sizeExprs.take(p)) }, $b) }.asExprOf[Any]
      }
      '{ Array[Any](${ Expr.ofSeq(values)}*) }

    def indexBody(i: Expr[Int]): Expr[FieldIndex] =
      indexExprs.zipWithIndex.foldRight('{ throw new IndexOutOfBoundsException($i) }: Expr[FieldIndex]) {
        case ((e, k), acc) => '{ if $i == ${ Expr(k) } then $e else $acc }
      }

    '{
      new Pack[T] with PackProduct[T]:
        val mirror: Mirror.ProductOf[T] = $m

        lazy val size: Int = ${ sumExpr(sizeExprs :+ Expr(boolByteSize)) }

        def pack(e: T, b: java.nio.ByteBuffer): Unit = ${ packBody('e, 'b) }

        def unpack(index: Int, b: IArray[Byte]): T =
          val values = ${ valuesBody('index, 'b) }
          mirror.fromProduct(Tuple.fromArray(values))

        def index(i: Int): FieldIndex = ${ indexBody('i) }
    }