class iso C
primitive P
fun apply(c: C): C iso^ ? => error
actor Main
new create(env: Env) =>
var c = C
try
  c = P(consume c) ?
end
