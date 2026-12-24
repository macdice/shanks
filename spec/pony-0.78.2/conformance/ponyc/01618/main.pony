class iso C
var s: Array[U8] iso
new iso create() => s = recover s.create() end
actor Main
new create(env: Env) =>
try
  dostuff(C)?
end
fun ref dostuff(c: C) ? =>
c.s = (try error else error end; consume c.s)