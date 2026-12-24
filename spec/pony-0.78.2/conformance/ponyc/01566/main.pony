class iso C
var s: Array[U8] iso
new iso create() => s = recover s.create() end
fun ref do3() => s
actor Main
new create(env: Env) =>
try
  dostuff()?
end
fun ref do1(z: Array[U8] iso, y: None): Array[U8] iso^ =>
consume z
fun ref dostuff() ? =>
var c = C
c.s = do1(consume c.s, c.do3())
error