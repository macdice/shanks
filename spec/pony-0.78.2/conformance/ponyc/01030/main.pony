class iso C
primitive P
fun apply() ? => error
actor Main
new create(env: Env) =>
let c = C
try
  while true do
    P() ?
    break
  end
  let d = consume c
else
  let d = consume c
end