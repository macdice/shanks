class iso C
primitive P
fun apply(c: C): C iso^ ? => error
actor Main
var c: C
new create(env: Env) =>
c = C
try
  c = P(consume c) ?
end
