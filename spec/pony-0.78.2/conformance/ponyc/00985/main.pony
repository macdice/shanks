class iso C
primitive P
fun apply(c: C) => None
actor Main
new create(env: Env) =>
let c = C
repeat
P(consume c)
until false end