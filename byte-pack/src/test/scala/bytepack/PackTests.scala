package bytepack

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


import org.scalatest.funsuite.AnyFunSuite

import java.nio.ByteBuffer

object PackTests:
  enum En derives EnumMirror :
    case V1, V2

  case class TestClass(i: Int, x: Float, e: En, e2: Option[En], e3: Option[En])
  case class UpperClass(testClass: TestClass, j: Byte)

class PackTests extends AnyFunSuite:

  test("BytePack should work"):
    val buffer = ByteBuffer.allocate(4)
    buffer.putFloat(9.0)
    assert(BytePack.extractFloat(IArray.unsafeFromArray(buffer.array())) == 9.0f)

  test("Packing and unpacking should return the same case class"):
    import PackTests.*
    val p = UpperClass(TestClass(9, 8.0, En.V2, None, Some(En.V1)), 8.toByte)
    val packed = Pack.pack(p)

    assert(p == Pack.unpack[UpperClass](packed))
    assert(Pack.access[UpperClass](_.j).get(packed) == 8.toByte)

    def unpackMethod = Pack.access[UpperClass](_.j).get
    assert(unpackMethod(packed) == 8.toByte)

    assert(Pack.access[UpperClass](_.testClass.i).get(packed) == 9)
    assert(Pack.access[UpperClass](_.testClass.x).get(packed) == 8.0)

  test("Index should be correct"):
    import PackTests.*
    val p = UpperClass(TestClass(9, 8.0, En.V2, None, Some(En.V1)), 8.toByte)
    val packed = Pack.pack(p)
    assert(Pack.indexOf[UpperClass](1) == FieldIndex.Simple(11))
    assert(packed.toIArray(Pack.indexOf[UpperClass](1).byteOffset) == 8.toByte)
    assert(Pack.indexOf[UpperClass](_.j) == FieldIndex.Simple(11))

  test("Modify should work"):
    import PackTests.*
    val p = UpperClass(TestClass(9, 8.0, En.V2, None, Some(En.V1)), 8.toByte)
    val packed = Pack.pack(p)

    val modifyX = Pack.access[UpperClass](_.testClass.x)
    val modifyJ = Pack.access[UpperClass](_.j)

    val newPacked = Pack.modify(packed, modifyX.set(20.0f), modifyJ.set(50.toByte), modifyJ.modify(x => (x * 2).toByte))


    assert(Pack.unpack[UpperClass](packed) == p)
    assert(Pack.unpack[UpperClass](newPacked) == p.copy(testClass = p.testClass.copy(x = 20.0f), j = 100.toByte))

  test("Booleans should be packed"):
    val b: Boolean = false
    val packedB = Pack.pack(b)
    assert(packedB.toIArray.length == 1)
    assert(!Pack.unpack[Boolean](packedB))

    case class TestBoolean(b: Boolean, i: Int, b2: Boolean, b3: Boolean)
    val tb = TestBoolean(true, 8, true, false)
    assert(Pack.unpack[TestBoolean](Pack.pack(tb)) == tb)

    val packedTb = Pack.pack(tb)
    assert(packedTb.toIArray.length == 5)
    assert(Pack.indexOf[TestBoolean](1) == FieldIndex.Simple(0))
    assert(Pack.indexOf[TestBoolean](0) == FieldIndex.BooleanIndex(4, 0))
    assert(Pack.indexOf[TestBoolean](2) == FieldIndex.BooleanIndex(4, 1))
    assert(Pack.indexOf[TestBoolean](3) == FieldIndex.BooleanIndex(4, 2))
    assert(Pack.indexOf[TestBoolean](_.b2) == FieldIndex.BooleanIndex(4, 1))
    assert(Pack.indexOf[TestBoolean](_.i) == FieldIndex.Simple(0))
    assert(packedTb.toIArray(4) == 3.toByte)

    case class TestAllBoolean(a: Boolean, b: Boolean, c: Boolean)
    val tab = TestAllBoolean(true, false, true)

    assert(Pack.unpack[TestAllBoolean](Pack.pack(tab)) == tab)
    assert(Pack.pack(tab).toIArray.length == 1)



    case class TestLongAllBoolean(a: Boolean, b: Boolean, c: Boolean, d: Boolean, e: Boolean, f: Boolean, g: Boolean, h: Boolean, i: Boolean)
    val tlab = TestLongAllBoolean(true, false, true, false, true, true, false, false, true)

    assert(Pack.unpack[TestLongAllBoolean](Pack.pack(tlab)) == tlab)
    assert(Pack.pack(tlab).toIArray.length == 2)

  test("Mixed types with booleans should gather booleans at the end"):
    import PackTests.*

    case class Mixed(b0: Boolean, i: Int, l: Long, b1: Boolean, d: Double, s: Short, e: En, b2: Boolean, o: Option[En], b3: Boolean, f: Float, b4: Boolean, by: Byte)
    val m = Mixed(true, 9, 123456789L, false, 2.5, 7.toShort, En.V2, true, Some(En.V1), false, 8.0f, true, 3.toByte)
    val packedM = Pack.pack(m)

    assert(Pack.unpack[Mixed](packedM) == m)
    // non-boolean fields: i(4) l(8) d(8) s(2) e(1) o(1) f(4) by(1) = 29, plus 1 byte for 5 booleans
    assert(packedM.toIArray.length == 30)

    assert(Pack.indexOf[Mixed](1) == FieldIndex.Simple(0))
    assert(Pack.indexOf[Mixed](2) == FieldIndex.Simple(4))
    assert(Pack.indexOf[Mixed](4) == FieldIndex.Simple(12))
    assert(Pack.indexOf[Mixed](5) == FieldIndex.Simple(20))
    assert(Pack.indexOf[Mixed](6) == FieldIndex.Simple(22))
    assert(Pack.indexOf[Mixed](8) == FieldIndex.Simple(23))
    assert(Pack.indexOf[Mixed](10) == FieldIndex.Simple(24))
    assert(Pack.indexOf[Mixed](12) == FieldIndex.Simple(28))
    assert(Pack.indexOf[Mixed](0) == FieldIndex.BooleanIndex(29, 0))
    assert(Pack.indexOf[Mixed](3) == FieldIndex.BooleanIndex(29, 1))
    assert(Pack.indexOf[Mixed](7) == FieldIndex.BooleanIndex(29, 2))
    assert(Pack.indexOf[Mixed](9) == FieldIndex.BooleanIndex(29, 3))
    assert(Pack.indexOf[Mixed](11) == FieldIndex.BooleanIndex(29, 4))

    // b0, b2, b4 set -> bits 0, 2, 4 -> 1 + 4 + 16 = 21
    assert(packedM.toIArray(29) == 21.toByte)

    assert(Pack.indexOf[Mixed](_.i) == FieldIndex.Simple(0))
    assert(Pack.indexOf[Mixed](_.b2) == FieldIndex.BooleanIndex(29, 2))
    assert(Pack.access[Mixed](_.l).get(packedM) == 123456789L)
    assert(Pack.access[Mixed](_.e).get(packedM) == En.V2)

    // boolean accessors are bit-aware and do not clobber neighboring bits
    assert(Pack.access[Mixed](_.b2).get(packedM))
    assert(!Pack.access[Mixed](_.b1).get(packedM))

    val modified = Pack.modify(packedM, Pack.access[Mixed](_.i).set(42), Pack.access[Mixed](_.o).set(None))
    assert(Pack.unpack[Mixed](modified) == m.copy(i = 42, o = None))

    val modBool = Pack.modify(packedM, Pack.access[Mixed](_.b2).set(false), Pack.access[Mixed](_.b4).modify(!_))
    assert(Pack.unpack[Mixed](modBool) == m.copy(b2 = false, b4 = false))
    assert(modBool.toIArray(29) == 1.toByte)

  test("More than 8 booleans should span multiple trailing bytes"):
    case class ManyBools(i: Int, b0: Boolean, b1: Boolean, b2: Boolean, b3: Boolean, b4: Boolean, b5: Boolean, b6: Boolean, b7: Boolean, b8: Boolean, l: Long)
    val mb = ManyBools(5, true, false, true, false, true, false, true, false, true, 99L)
    val packedMb = Pack.pack(mb)

    assert(Pack.unpack[ManyBools](packedMb) == mb)
    // i(4) + l(8) = 12, plus 2 bytes for 9 booleans
    assert(packedMb.toIArray.length == 14)
    assert(Pack.indexOf[ManyBools](0) == FieldIndex.Simple(0))
    assert(Pack.indexOf[ManyBools](10) == FieldIndex.Simple(4))
    assert(Pack.indexOf[ManyBools](1) == FieldIndex.BooleanIndex(12, 0))
    assert(Pack.indexOf[ManyBools](8) == FieldIndex.BooleanIndex(12, 7))
    assert(Pack.indexOf[ManyBools](9) == FieldIndex.BooleanIndex(13, 0))
    // first byte: b0, b2, b4, b6 set -> bits 0, 2, 4, 6 -> 1 + 4 + 16 + 64 = 85
    assert(packedMb.toIArray(12) == 85.toByte)
    // second byte: b8 set -> bit 0 -> 1
    assert(packedMb.toIArray(13) == 1.toByte)
    assert(Pack.indexOf[ManyBools](_.b2) == FieldIndex.BooleanIndex(12, 2))

  test("Nested case classes with booleans"):
    case class Inner(b: Boolean, x: Int, b2: Boolean)
    case class Outer(inner: Inner, b: Boolean, l: Long)
    val o = Outer(Inner(true, 7, false), true, 55L)
    val packedO = Pack.pack(o)

    assert(Pack.unpack[Outer](packedO) == o)
    // Inner: x(4) + 1 byte for 2 booleans = 5; Outer: inner(5) + l(8) + 1 byte = 14
    assert(Pack.size[Inner] == 5)
    assert(Pack.size[Outer] == 14)
    assert(Pack.indexOf[Inner](1) == FieldIndex.Simple(0))
    assert(Pack.indexOf[Inner](0) == FieldIndex.BooleanIndex(4, 0))
    assert(Pack.indexOf[Inner](2) == FieldIndex.BooleanIndex(4, 1))
    assert(Pack.indexOf[Outer](0) == FieldIndex.Simple(0))
    assert(Pack.indexOf[Outer](2) == FieldIndex.Simple(5))
    assert(Pack.indexOf[Outer](1) == FieldIndex.BooleanIndex(13, 0))
    assert(Pack.indexOf[Outer](_.inner.b2) == FieldIndex.BooleanIndex(4, 1))
    assert(Pack.indexOf[Outer](_.l) == FieldIndex.Simple(5))
    assert(packedO.toIArray(4) == 1.toByte)
    assert(packedO.toIArray(13) == 1.toByte)
    assert(Pack.access[Outer](_.inner.x).get(packedO) == 7)
    assert(Pack.access[Outer](_.b).get(packedO))
    assert(Pack.access[Outer](_.inner.b).get(packedO))
    assert(!Pack.access[Outer](_.inner.b2).get(packedO))

    val modified = Pack.modify(packedO, Pack.access[Outer](_.l).set(66L), Pack.access[Outer](_.inner.x).set(8))
    assert(Pack.unpack[Outer](modified) == o.copy(inner = o.inner.copy(x = 8), l = 66L))

    val modNested = Pack.modify(packedO, Pack.access[Outer](_.inner.b2).set(true), Pack.access[Outer](_.b).set(false))
    assert(Pack.unpack[Outer](modNested) == o.copy(inner = o.inner.copy(b2 = true), b = false))
    assert(modNested.toIArray(4) == 3.toByte)
    assert(modNested.toIArray(13) == 0.toByte)
