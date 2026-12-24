class val Pair[A: Any #share, B: Any #share]
  let first: A
  let second: B
  new val create(a: A, b: B) => first = a; second = b
struct SPair[A: Any #share, B: Any #share]
  let first: A
  let second: B
  new create(a: A, b: B) => first = a; second = b
interface Test
  fun z[A: Any #share, U: U8, I: I32]
    (p_a_u: Pair[A, U], p_u_i: Pair[U, I],
     p_a_u8: Pair[A, U8], p_u_u8: Pair[U, U8],
     sp_u8_a: SPair[U8, A], sp_u8_u8: SPair[U8, U8],
     sp_u8_i32: SPair[U8, I32])