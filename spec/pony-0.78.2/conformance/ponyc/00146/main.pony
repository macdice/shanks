class Container[K: Any #any]
  var _data: (K | U32) = U32(0)
  fun box lookup(): (this->K! | None) =>
    match _data
    | let k: this->K! => k
    else
      None
    end
actor Main
  new create(env: Env) => None