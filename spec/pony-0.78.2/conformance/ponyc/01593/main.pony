class iso C
var s: Array[U8] iso
new iso create() => s = recover s.create() end
actor Main
new create(env: Env) =>
try
  dostuff()?
end
fun ref dostuff() ? =>
let c = C
c.s = blah(consume c.s)
error
fun ref blah(d: Array[U8] iso): Array[U8] iso^ =>
let c = C
c.s = consume c.s
consume d