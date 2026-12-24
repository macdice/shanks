primitive R
  fun i8(): I8 => 0
  fun i16(): I16 => 0
  fun i32(): I32 => 0
  fun i64(): I64 => 0
  fun i128(): I128 => 0
  fun ilong(): ILong => 0
  fun isize(): ISize => 0
  fun u8(): U8 => 0
  fun u16(): U16 => 0
  fun u32(): U32 => 0
  fun u64(): U64 => 0
  fun u128(): U128 => 0
  fun ulong(): ULong => 0
  fun usize(): USize => 0
  fun f32(): F32 => 0
  fun f64(): F64 => 0
  fun bool(): Bool => true
  fun obj(): R => R
actor Main
  new create(env: Env) =>
    R.i8() ; R.i16() ; R.i32() ; R.i64() ; R.i128()
    R.ilong() ; R.isize()
    R.u8() ; R.u16() ; R.u32() ; R.u64() ; R.u128()
    R.ulong() ; R.usize()
    R.f32() ; R.f64() ; R.bool() ; R.obj()