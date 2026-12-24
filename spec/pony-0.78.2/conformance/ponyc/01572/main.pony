class iso C
var s: Array[U8] iso
var c: Array[U8] iso
new iso create() =>
s = recover s.create() end
c = recover c.create() end
fun ref do2() =>
c = consume c
actor Main
new create(env: Env) =>
try
  dostuff()?
end
fun ref do1(z: Array[U8] iso, y: Array[U8] iso):
  (Array[U8] iso^, Array[U8] iso^)
=>
(consume z, consume y)
fun ref dostuff() ? =>
var c = C
var d = C
(c.s, d.s) = do1(consume c.s, consume d.s)
error