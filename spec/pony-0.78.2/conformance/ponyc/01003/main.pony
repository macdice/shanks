class iso C
var s: Array[U8] iso
new iso create() => s = recover s.create() end
actor Main
new create(env: Env) =>
try
  dostuff()?
end
fun ref blah(d: Array[U8] iso, n: USize): Array[U8] iso^ =>
consume d
fun ref dostuff() ? =>
var c: C = C
c.s = blah(consume c.s, c.s.size())
error