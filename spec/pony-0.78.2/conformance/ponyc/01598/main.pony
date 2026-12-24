class iso C
var s: Array[U8] iso
new iso create() => s = recover s.create() end
actor Main
var d: C
new create(env: Env) =>
d = C
try
  dostuff()?
end
fun ref do1(z: Array[U8] iso, y: C): (Array[U8] iso^, C iso^) =>
(consume z, consume y)
fun ref dostuff() ? =>
let c = C
c.s = do1(consume c.s, consume c)
error