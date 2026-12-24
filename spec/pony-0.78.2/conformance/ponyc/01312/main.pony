type Pair is (String, U64)
actor Main
  new create(env: Env) =>
    let x: Pair iso^ = ("hello", 42)