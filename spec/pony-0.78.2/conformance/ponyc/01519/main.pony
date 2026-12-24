class iso C
embed s: Array[U8] iso
new iso create() => s = recover s.create() end
actor Main
embed c: C
new create(env: Env) =>
c = C
dostuff()
fun ref dostuff() =>
c.s = consume c.s