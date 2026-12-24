primitive A
  fun foo(a: U64, b: U64): U64 => a
  fun bar(x: U64, y: U64): U64 => x

primitive B
  fun foo(b: U64, c: U64): U64 => b
  fun bar(x: U64, y: U64): U64 => x

actor Main
  new create(env: Env) =>
    let aba = add_ab(A)
    let abb = add_ab(B)
    let bca = add_bc(A)
    let bcb = add_bc(B)
    let xya = add_xy(A)
    let xyb = add_xy(B)

  fun add_ab(uni: (A | B)): U64 =>
    uni.foo(where a = 80, b = 8)

  fun add_bc(uni: (A | B)): U64 =>
    uni.foo(where b = 80, c = 8)

  fun add_xy(uni: (A | B)): U64 =>
    uni.bar(where x = 80, y = 8)

