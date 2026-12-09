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

object LongCaseClassBooleanTests:
  enum En derives EnumMirror:
    case V1, V2

  // 25 fields: 16 non-boolean fields (64 bytes), then 9 booleans in 2 trailing bytes (66 total)
  case class LongMixed(
    i0: Int, b0: Boolean, l0: Long, b1: Boolean, d0: Double, s0: Short, by0: Byte, f0: Float,
    b2: Boolean, i1: Int, e0: En, b3: Boolean, o0: Option[En], b4: Boolean, l1: Long, b5: Boolean,
    d1: Double, i2: Int, b6: Boolean, s1: Short, b7: Boolean, by1: Byte, f1: Float, b8: Boolean, i3: Int)

  // 24 boolean fields only, bit-packed into 3 trailing bytes
  case class LongBooleans(
    b0: Boolean, b1: Boolean, b2: Boolean, b3: Boolean, b4: Boolean, b5: Boolean, b6: Boolean, b7: Boolean,
    b8: Boolean, b9: Boolean, b10: Boolean, b11: Boolean, b12: Boolean, b13: Boolean, b14: Boolean, b15: Boolean,
    b16: Boolean, b17: Boolean, b18: Boolean, b19: Boolean, b20: Boolean, b21: Boolean, b22: Boolean, b23: Boolean)

  // 12 booleans interleaved with other types, spanning 2 trailing bytes
  case class Interleaved(
    b0: Boolean, s0: Short, b1: Boolean, b2: Boolean, i0: Int, b3: Boolean, l0: Long,
    b4: Boolean, b5: Boolean, b6: Boolean, b7: Boolean, d0: Double,
    b8: Boolean, b9: Boolean, b10: Boolean, b11: Boolean)

  case class InnerLong(b0: Boolean, x: Int, b1: Boolean, y: Long)
  case class OuterLong(a: InnerLong, b: Boolean, z: Double, i: Int)

class LongCaseClassBooleanTests extends AnyFunSuite:
  import LongCaseClassBooleanTests.*

  val lm = LongMixed(
    1, true, 10L, false, 1.5, 2.toShort, 3.toByte, 4.5f,
    true, 5, En.V2, false, Some(En.V1), true, 20L, true,
    2.5, 6, false, 7.toShort, true, 8.toByte, 9.5f, true, 9)

  test("Long mixed case class: pack, unpack, size and indexes"):
    val packed = Pack.pack(lm)
    assert(Pack.size[LongMixed] == 66 && packed.toIArray.length == 66)
    assert(Pack.unpack[LongMixed](packed) == lm)
    assert(Pack.indexOf[LongMixed](0) == FieldIndex.Simple(0))
    assert(Pack.indexOf[LongMixed](2) == FieldIndex.Simple(4))
    assert(Pack.indexOf[LongMixed](24) == FieldIndex.Simple(60))
    assert(Pack.indexOf[LongMixed](1) == FieldIndex.BooleanIndex(64, 0))
    assert(Pack.indexOf[LongMixed](20) == FieldIndex.BooleanIndex(64, 7))
    assert(Pack.indexOf[LongMixed](_.b8) == FieldIndex.BooleanIndex(65, 0))
    assert(Pack.indexOf[LongMixed](_.i3) == FieldIndex.Simple(60))
    // b0, b2, b4, b5, b7 set -> 1 + 4 + 16 + 32 + 128 = 181; b8 set -> 1
    assert(packed.toIArray(64) == 181.toByte && packed.toIArray(65) == 1.toByte)

  test("Accessors read every kind of field in a long case class"):
    val packed = Pack.pack(lm)
    assert(Pack.access[LongMixed](_.i0).get(packed) == 1)
    assert(Pack.access[LongMixed](_.l0).get(packed) == 10L)
    assert(Pack.access[LongMixed](_.d0).get(packed) == 1.5)
    assert(Pack.access[LongMixed](_.s0).get(packed) == 2.toShort)
    assert(Pack.access[LongMixed](_.by0).get(packed) == 3.toByte)
    assert(Pack.access[LongMixed](_.f0).get(packed) == 4.5f)
    assert(Pack.access[LongMixed](_.e0).get(packed) == En.V2)
    assert(Pack.access[LongMixed](_.o0).get(packed) == Some(En.V1))
    assert(Pack.access[LongMixed](_.b0).get(packed))
    assert(!Pack.access[LongMixed](_.b1).get(packed))
    assert(Pack.access[LongMixed](_.b7).get(packed))
    assert(Pack.access[LongMixed](_.b8).get(packed))
    assert(Pack.access[LongMixed](_.i3).get(packed) == 9)
    val getD0 = Pack.access[LongMixed](_.d0).get
    assert(getD0(packed) == 1.5)

  test("Modify updates non-boolean and boolean fields without clobbering neighbors"):
    val packed = Pack.pack(lm)
    val modified = Pack.modify(
      packed,
      Pack.access[LongMixed](_.i0).set(100),
      Pack.access[LongMixed](_.l0).modify(_ * 2),
      Pack.access[LongMixed](_.o0).set(None),
      Pack.access[LongMixed](_.b0).set(false),
      Pack.access[LongMixed](_.b1).set(true),
      Pack.access[LongMixed](_.b6).set(true),
      Pack.access[LongMixed](_.b8).modify(!_),
      Pack.access[LongMixed](_.i2).set(50),
      Pack.access[LongMixed](_.i2).set(61))
    assert(Pack.unpack[LongMixed](modified) ==
      lm.copy(i0 = 100, l0 = 20L, o0 = None, b0 = false, b1 = true, b6 = true, b8 = false, i2 = 61))
    // new b0..b7 = F,T,T,F,T,T,T,T -> 2 + 4 + 16 + 32 + 64 + 128 = 246; b8 toggled off -> 0
    assert(modified.toIArray(64) == 246.toByte && modified.toIArray(65) == 0.toByte)
    // the original packed value is left unchanged
    assert(Pack.unpack[LongMixed](packed) == lm)

  test("Mutation applies directly to a packed value"):
    val packed = Pack.pack(lm)
    val modified = Pack.access[LongMixed](_.i3).set(42)(packed)
    assert(Pack.access[LongMixed](_.i3).get(modified) == 42)
    assert(Pack.access[LongMixed](_.i3).get(packed) == 9)

  test("Long all-boolean case class spans multiple trailing bytes"):
    val lb = LongBooleans(true, false, false, true, false, false, true, false, false, true, false, false,
      true, false, false, true, false, false, true, false, false, true, false, false)
    val packed = Pack.pack(lb)
    assert(packed.toIArray.length == 3 && Pack.unpack[LongBooleans](packed) == lb)
    assert(Pack.indexOf[LongBooleans](9) == FieldIndex.BooleanIndex(1, 1))
    assert(Pack.indexOf[LongBooleans](23) == FieldIndex.BooleanIndex(2, 7))
    // true at q = 0,3,6 / 9,12,15 / 18,21 -> 73, 146, 36
    assert(packed.toIArray(0) == 73.toByte && packed.toIArray(1) == 146.toByte && packed.toIArray(2) == 36.toByte)
    val cleared = Pack.modify(packed,
      Pack.access[LongBooleans](_.b0).set(false),
      Pack.access[LongBooleans](_.b9).set(false),
      Pack.access[LongBooleans](_.b21).set(false))
    assert(cleared.toIArray(0) == 72.toByte && cleared.toIArray(1) == 144.toByte && cleared.toIArray(2) == 4.toByte)
    assert(Pack.unpack[LongBooleans](cleared) == lb.copy(b0 = false, b9 = false, b21 = false))

  test("Interleaved booleans keep bit positions across the byte boundary"):
    val v = Interleaved(true, 1.toShort, false, true, 2, true, 3L, false, true, false, true, 4.0,
      true, false, true, false)
    val packed = Pack.pack(v)
    assert(packed.toIArray.length == 24 && Pack.unpack[Interleaved](packed) == v)
    assert(Pack.indexOf[Interleaved](1) == FieldIndex.Simple(0))
    assert(Pack.indexOf[Interleaved](11) == FieldIndex.Simple(14))
    assert(Pack.indexOf[Interleaved](_.b8) == FieldIndex.BooleanIndex(23, 0))
    // b0..b7 = T,F,T,T,F,T,F,T -> 173; b8..b11 = T,F,T,F -> 5
    assert(packed.toIArray(22) == 173.toByte && packed.toIArray(23) == 5.toByte)
    val modified = Pack.modify(packed,
      Pack.access[Interleaved](_.b8).set(false),
      Pack.access[Interleaved](_.b11).modify(!_),
      Pack.access[Interleaved](_.i0).set(20))
    assert(Pack.unpack[Interleaved](modified) == v.copy(b8 = false, b11 = true, i0 = 20))
    assert(modified.toIArray(22) == 173.toByte && modified.toIArray(23) == 12.toByte)

  test("Nested accessors on long case classes with booleans"):
    val o = OuterLong(InnerLong(true, 7, false, 55L), true, 3.5, 42)
    val packed = Pack.pack(o)
    assert(Pack.size[InnerLong] == 13 && Pack.size[OuterLong] == 26)
    assert(Pack.unpack[OuterLong](packed) == o)
    assert(Pack.indexOf[OuterLong](_.a.b1) == FieldIndex.BooleanIndex(12, 1))
    assert(Pack.indexOf[OuterLong](_.z) == FieldIndex.Simple(13))
    assert(Pack.indexOf[OuterLong](_.b) == FieldIndex.BooleanIndex(25, 0))
    assert(packed.toIArray(12) == 1.toByte && packed.toIArray(25) == 1.toByte)
    assert(Pack.access[OuterLong](_.a.x).get(packed) == 7)
    assert(Pack.access[OuterLong](_.a.b0).get(packed))
    assert(!Pack.access[OuterLong](_.a.b1).get(packed))
    val modified = Pack.modify(packed,
      Pack.access[OuterLong](_.a.b1).set(true),
      Pack.access[OuterLong](_.b).set(false),
      Pack.access[OuterLong](_.a.x).modify(_ + 1))
    assert(Pack.unpack[OuterLong](modified) == o.copy(a = o.a.copy(b1 = true, x = 8), b = false))
    assert(modified.toIArray(12) == 3.toByte && modified.toIArray(25) == 0.toByte)
