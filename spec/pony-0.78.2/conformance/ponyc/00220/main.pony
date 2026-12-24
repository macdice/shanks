interface val Gettable
  fun val get(): I64
type \c_api\ MyGettable is Gettable
actor Main
  new create(env: Env) => None