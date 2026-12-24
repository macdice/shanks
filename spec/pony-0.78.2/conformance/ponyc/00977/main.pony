class iso C
primitive P
fun apply(c: C): C iso^ => consume c
actor Main
var c: C
new create(env: Env) =>
c = C
c = P(consume c)