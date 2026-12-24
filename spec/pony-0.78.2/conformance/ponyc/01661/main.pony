class C
class Box[A]
  let value: A
  new create(value': A) => value = consume value'
  fun ref check(c: C): Bool => value is c
actor Main
  new create(env: Env) => None