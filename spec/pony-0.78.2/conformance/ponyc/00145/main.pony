class Container[K: Any val]
  var _data: (K | None) = None
  fun box lookup(): (this->K | None) =>
    match _data
    | let k: this->K => k
    else
      None
    end
actor Main
  new create(env: Env) => None