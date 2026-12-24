class \c_api\ val Foo[A]
  let _x: A
  new val create(x: A) => _x = x
actor Main
  new create(env: Env) => None