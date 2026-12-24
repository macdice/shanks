class Holder
  let _s: (String | None) = "hello"
  fun box get(): (this->String | None) =>
    match _s
    | let s: this->String => s
    else
      None
    end
actor Main
  new create(env: Env) => None