struct Ok
class Whoops
  embed ok: Ok = Ok
  embed not_ok: Pointer[None] = Pointer[None]
  embed also_not_ok: NullablePointer[Ok] = NullablePointer[Ok](Ok)
actor Main
new create(env: Env) =>
  Whoops