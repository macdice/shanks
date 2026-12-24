class val Quad[A: Any #share, B: Any #share,
               C: Any #share, D: Any #share]
  let a: A
  let b: B
  let c: C
  let d: D
  new val create(a': A, b': B, c': C, d': D) =>
    a = a'; b = b'; c = c'; d = d'
interface Test
  fun z[A: Any #share, B: Any #share]
    (q_aabb: Quad[A, A, B, B],
     q_reject: Quad[String val, U8, I32, I32],
     q_accept: Quad[String val, String val, I32, I32])