class iso C
primitive P
fun apply(c: C) ? => error
actor Main
new create(env: Env) =>
let x = C
let y = C
try
  P(consume x) ?
  let z = consume y
else
  let z = consume x
end