class iso C
primitive P
fun apply() ? => error
actor Main
new create(env: Env) =>
var c = C
try
  P() ?
  c = consume c
  P() ?
else
  let d = consume c
end