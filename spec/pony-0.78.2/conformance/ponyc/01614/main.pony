class iso C
var s: Array[U8] iso
new iso create() => s = recover s.create() end
actor Main
new create(env: Env) =>
dostuff(C)
fun ref dostuff(c: C) =>
try
  let d = consume c.s
  c.s = consume d
  error
end
