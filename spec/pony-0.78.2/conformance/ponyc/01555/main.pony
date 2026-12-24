class iso C
var s: Array[U8] iso
new iso create() => s = recover s.create() end
actor Main
new create(env: Env) =>
var c = C
var x: (C | None) = None
try
  c.s = (x as C; consume c.s)
end