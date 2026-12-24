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
fun ref dostuff() ? =>
c.s = blah(consume c.s)
error
fun ref blah(d: Array[U8] iso): Array[U8] iso^ =>
c.s = consume c.s
consume d