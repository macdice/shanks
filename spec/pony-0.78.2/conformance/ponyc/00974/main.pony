class iso C
primitive P
fun apply(c: C) => None
actor Main
new create(env: Env) =>
var c = C
consume c
P(consume c)