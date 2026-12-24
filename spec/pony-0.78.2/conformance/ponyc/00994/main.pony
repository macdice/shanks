class iso C
fun ref blah(d: C): C iso^ =>
consume d
actor Main
var c: C
new create(env: Env) =>
c = C
try
  dostuff()?
end
fun ref dostuff() ? =>
c = c.blah(consume c)
error