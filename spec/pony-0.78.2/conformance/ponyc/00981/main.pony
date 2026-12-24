class iso C
primitive P
fun apply(c: C) ? => error
actor Main
var c: C
new create(env: Env) =>
c = C
try
  P(consume c) ?end