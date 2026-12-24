class iso C
primitive P
fun apply(c: C) ? => error
actor Main
new create(env: Env) =>
foo(true)
fun foo(cond: Bool) =>
let c = C
try
  if cond then P(consume c) ? end
else
  let d = consume c
end