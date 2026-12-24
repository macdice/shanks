actor Main
  new create(env: Env) =>
    match foo
    | None => None
    end
  fun foo() =>
    None