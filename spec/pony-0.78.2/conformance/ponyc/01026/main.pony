class iso C
primitive P
fun apply() ? => error
actor Main
new create(env: Env) =>
foo(C)
fun foo(c: C iso) =>
try
  let cond = (consume c; true)
  if cond then P() ? end
else
  let d = consume c
end