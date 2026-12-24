class iso C
var s: Array[U8] iso
new iso create() => s = recover s.create() end
actor Main
new create(env: Env) =>
try
  dostuff()?
end
fun ref do2() =>
let c = C
c.s
fun ref do1(z: Array[U8] iso): Array[U8] iso^ =>
do2()
consume z
fun ref dostuff() ? =>
let c = C
c.s = do1(consume c.s)
error