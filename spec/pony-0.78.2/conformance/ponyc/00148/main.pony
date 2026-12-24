class Holder[T: Any #any]
  var _a: (T | None) = None
  fun box get(): (this->T | None) =>
    match _a
    | let t: this->T => t
    else
      None
    end
actor Main
  new create(env: Env) => None