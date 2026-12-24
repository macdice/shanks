class iso C
var s: Array[U8] iso
new iso create() => s = recover s.create() end
primitive P
fun apply(a: Array[U8] iso): Array[U8] iso^ ? => error
actor Main
new create(env: Env) =>
dostuff(C)
fun ref dostuff(c: C) =>
try
  c.s = P(consume c.s) ?
end
