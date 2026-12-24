class iso C
embed s: Array[U8] iso
new iso create() => s = recover s.create() end
actor Main
new create(env: Env) =>
dostuff()
fun ref dostuff() =>
let c = C
c.s = consume c.s