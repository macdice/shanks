class iso C
var s: Array[U8] iso
new iso create() => s = recover s.create() end
fun ref do2() =>
var c = String
c = consume c
actor Main
embed c: C
var d: C
new create(env: Env) =>
c = C
d = C
try
  dostuff()?
end
fun ref do1(z: Array[U8] iso): Array[U8] iso^ =>
c.do2()
consume z
fun ref dostuff() ? =>
c.s = do1(consume c.s)
error