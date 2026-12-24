class iso C
actor Main
var c: C
new create(env: Env) =>
c = C
try
  dostuff()?
end
fun ref dostuff() ? =>
c = blah(consume c)
error
fun ref blah(d: C): C iso^ =>
c = consume c
consume d