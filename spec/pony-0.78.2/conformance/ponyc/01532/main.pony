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
c.s = if true then error else consume c.s end