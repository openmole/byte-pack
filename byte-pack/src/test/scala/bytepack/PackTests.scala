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
    assert(Pack.indexOf[UpperClass](1) == 11)
    assert(packed.toIArray(Pack.indexOf[UpperClass](1)) == 8.toByte)
    assert(Pack.indexOf[UpperClass](_.j) == 11)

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

    case class TestAllBoolean(a: Boolean, b: Boolean, c: Boolean)
    val tab = TestAllBoolean(true, false, true)

    assert(Pack.unpack[TestAllBoolean](Pack.pack(tab)) == tab)
    assert(Pack.pack(tab).toIArray.length == 1)



    case class TestLongAllBoolean(a: Boolean, b: Boolean, c: Boolean, d: Boolean, e: Boolean, f: Boolean, g: Boolean, h: Boolean, i: Boolean)
    val tlab = TestLongAllBoolean(true, false, true, false, true, true, false, false, true)

    assert(Pack.unpack[TestLongAllBoolean](Pack.pack(tlab)) == tlab)
    assert(Pack.pack(tlab).toIArray.length == 2)
