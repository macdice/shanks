class iso C
primitive P
fun apply(c: C) ? => error
actor Main
new create(env: Env) =>
var c = C
try
  P(consume c) ?end