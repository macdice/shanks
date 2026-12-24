class iso C
primitive P
fun apply() ? => error
actor Main
new create(env: Env) =>
foo(C)
fun foo(c: C iso) =>
try
  P() ?
  let d = consume c
else
  let d = consume c
end