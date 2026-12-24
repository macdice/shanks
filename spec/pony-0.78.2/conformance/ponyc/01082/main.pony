class Generic[T]
  fun get(f: {(): T^}): T =>
    f()
class A
actor Main
  new create(env: Env) =>
    Generic[A iso^].get({() => A})
