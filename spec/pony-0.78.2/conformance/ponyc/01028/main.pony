class iso C
var x: U32 = 0
fun iso foo(): (C iso^ | None) =>
try
  P() ?
  consume this
else
  x = 42
  None
end
primitive P
fun apply() ? => error
actor Main
new create(env: Env) => None