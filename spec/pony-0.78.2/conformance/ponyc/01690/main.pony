class D
  new create() => None
  fun dispose() => None
actor Main
  new create(env: Env) =>
    with (a, _) = (D.create(), D.create()) do
      None
    end