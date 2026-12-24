class iso C
primitive P
fun apply() ? => error
actor Main
new create(env: Env) =>
foo(true)
fun foo(cond: Bool) =>
let c = C
try
  if cond then P() ? else let d = consume c end
else
  let d = consume c
end