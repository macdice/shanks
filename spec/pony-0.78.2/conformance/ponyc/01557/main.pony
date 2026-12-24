class iso C
var s: Array[U8] iso
new iso create() => s = recover s.create() end
primitive P
fun apply(a: Array[U8] iso): Array[U8] iso^ ? => error
actor Main
new create(env: Env) =>
try
  dostuff()?
end
fun ref dostuff() ? =>
var c = C
c.s = P(consume c.s) ?