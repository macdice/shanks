primitive P
type PA is P
type PV is P val
actor Main
  new create(env: Env) =>
    let y = PA.create()
    PA.create() is y
    let z = PV.create()
    PV.create() is z