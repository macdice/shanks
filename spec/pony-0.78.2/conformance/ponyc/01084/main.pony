type Arg is (A iso^ | None)
class Generic[T]
  fun get(f: {(): T^}): T =>
    f()
class A
actor Main
  new create(env: Env) =>
    Generic[Arg].get({() => A})
