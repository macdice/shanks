class iso C
primitive P
fun apply(c: C): C iso^ ? => error
actor Main
var c: C
new create(env: Env) =>
c = C
try
  dostuff()?
end
fun ref dostuff() ? =>
c = P(consume c) ?