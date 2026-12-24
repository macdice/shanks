class iso C
var s: Array[U8] iso
new iso create() => s = recover s.create() end
actor Main
embed c: C
new create(env: Env) =>
c = C
try
  dostuff()?
end
fun ref blah(d: Array[U8] iso, n: USize): Array[U8] iso^ =>
consume d
fun ref dostuff() ? =>
c.s = blah(consume c.s, c.s.size())
error