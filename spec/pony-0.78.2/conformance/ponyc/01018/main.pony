class iso C
primitive P
fun apply() ? => error
actor Main
new create(env: Env) =>
var c = C
try
  P() ?
  if true then
    c = consume c
  end
else
  let d = consume c
end