class iso C
actor Main
new create(env: Env) =>
foo(true)
fun foo(cond: Bool) =>
let c = C
try
  if cond then error end
  let d = consume c
else
  let d = consume c
end