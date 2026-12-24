interface val X[Y: X[Y]]
  fun apply(y: X[Y])
type C is ((A | B) & X[(A | B)])
primitive A is X[C]
  fun apply(y: X[C]) => None
primitive B is X[C]
  fun apply(y: X[C]) => None
actor Main
  new create(env: Env) => None