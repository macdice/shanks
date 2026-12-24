class val C
new val create() => None
primitive P
fun apply(c: C) => None
actor Main
new create(env: Env) =>
repeat
let c1 = C
until
let c2 = C; true
else
let c3 = C
end
P(c1)
P(c2)
P(c3)