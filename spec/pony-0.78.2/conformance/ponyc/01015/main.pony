class iso C
primitive P
fun apply(c: C) ? => error
actor Main
new create(env: Env) =>
let c = C
try
  P(consume c) ?
else
  let d = consume c
end