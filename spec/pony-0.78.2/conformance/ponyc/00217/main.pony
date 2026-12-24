trait val Foo
  fun val get(): I64
trait val Bar
  fun val get(): I64
type \c_api\ Both is (Foo & Bar)
actor Main
  new create(env: Env) => None