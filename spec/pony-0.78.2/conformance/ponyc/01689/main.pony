class Disposable
  new create() => None
  fun ref set_exit(x: U32) => None
  fun dispose() => None
actor Main
  new create(env: Env) =>
    with d = Disposable do
      d.set_exit(10)
      return
    end