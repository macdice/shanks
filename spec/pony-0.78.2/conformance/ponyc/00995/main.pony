class iso C
let s: String
new iso create() => s = String
actor Main
var c: C
new create(env: Env) =>
c = C
try
  dostuff()?
end
fun ref blah(d: C, s: String): C iso^ =>
consume d
fun ref dostuff() ? =>
c = blah(consume c, c.s)
error