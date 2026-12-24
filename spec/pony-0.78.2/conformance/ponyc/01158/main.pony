type PRF is (String | U64)
primitive Foo
  fun apply(p1: PRF, p2: PRF): Bool =>
    match (p1, p2)
    | (let u1: U64, let s2: String) => true
    | (let s1: String, let u2: U64) => false
    | (let u1: U64, let u2: U64) => true
    | (let s1: String, let s2: String) => false
    end