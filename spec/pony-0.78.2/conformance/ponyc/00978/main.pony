class iso C
primitive P
fun apply(c: C) => None
actor Main
embed c: C
new create(env: Env) =>
c = C
P(consume c)