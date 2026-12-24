class iso C
var s: Array[U8] iso
var c: Array[U8] iso
new iso create() =>
s = recover s.create() end
c = recover c.create() end
fun ref do2() =>
c = consume c
actor Main
var d: C
new create(env: Env) =>
d = C
try
  dostuff()?
end
fun ref do1(z: Array[U8] iso, y: None): Array[U8] iso^ =>
consume z
fun ref dostuff() ? =>
var c = C
c.s = do1(consume c.s, c.do2())
error