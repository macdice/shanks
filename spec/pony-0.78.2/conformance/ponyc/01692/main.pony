class D
  new create() => None
  fun dispose() => None
actor Main
  new create(env: Env) =>
    with (a, b) = (D.create(), D.create()) do
      None
    end