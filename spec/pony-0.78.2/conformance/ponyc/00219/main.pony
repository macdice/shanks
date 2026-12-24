trait val Addable
  fun val add(y: I64): I64
type \c_api\ MyAddable is Addable
actor Main
  new create(env: Env) => None