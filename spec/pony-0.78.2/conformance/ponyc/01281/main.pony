trait T1
class C1
primitive P1
interface Test
  fun z(none: None, bool: Bool,
    u8: U8, u16: U16, u32: U32, usize: USize, u64: U64, u128: U128,
    i8: I8, i16: I16, i32: I32, isize: ISize, i64: I64, i128: I128,
    f32: F32, f64: F64,
    c1: C1, p1: P1, t1: T1,
    f32ornone: (F32 | None), f32andnone: (F32 & None),
    f32or64: (F32 | F64), f32and64: (F32 & F64))