class Disposable
  fun ref dispose() => None
actor Main
  fun a() ? =>
    with d = Disposable do
      error
    end
  new create(env: Env) =>
    try a()? end