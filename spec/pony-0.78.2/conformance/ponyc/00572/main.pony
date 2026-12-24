class Foo6c
  fun run() => test(true)
  fun test(q: Bool): F64 => try if q then 166 else error end else 73 end
