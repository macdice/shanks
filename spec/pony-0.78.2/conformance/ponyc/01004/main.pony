class iso C
var s: Array[U8] iso
new iso create() => s = recover s.create() end
actor Main
new create(env: Env) =>
try
  dostuff()?
end
fun ref dostuff() ? =>
let c: C = C
c.s = (consume c.s; consume c.s)
error