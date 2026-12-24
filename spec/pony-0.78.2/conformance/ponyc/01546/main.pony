class iso C
var s: Array[U8] iso
var c: Array[U8] iso
new iso create() =>
s = recover s.create() end
c = recover c.create() end
interface I
fun ref do1(z: Array[U8] iso): Array[U8] iso^
=>
consume z
class E is I
actor Main
embed c: C
var d: C
var e: I
new create(env: Env) =>
c = C
d = C
e = E
try
  dostuff()?
end
fun ref dostuff() ? =>
c.s = e.do1(consume c.s)
error