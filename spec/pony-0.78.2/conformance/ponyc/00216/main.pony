class val Foo
  fun val get(): I64 => 42
class val Bar
  fun val get(): I64 => 43
type \c_api\ Either is (Foo | Bar)
actor Main
  new create(env: Env) => None