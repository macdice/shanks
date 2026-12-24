trait T1
class C1
primitive P1
interface Test
  fun z(none: None, bool: Bool,
    u8: U8, u16: U16, u32: U32, usize: USize, u64: U64, u128: U128,
    i8: I8, i16: I16, i32: I32, isize: ISize, i64: I64, i128: I128,
    f32: F32, f64: F64,
    c1: C1, p1: P1, t1: T1,
    t1ornone: (T1 | None), t1andnone: (T1 val & None),
    c1ort1: (C1 | T1), c1andt1: (C1 & T1))