interface Foo
type Isect is (None & Foo)
actor Main
  new create(env: Env) =>
    Isect.create()