actor Main
  new create(env: Env) =>
    let x: (String | U32) = "hello"
    match x
    | let s: String => None
    end