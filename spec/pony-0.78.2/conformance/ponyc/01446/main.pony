class iso C
actor Main
var c: C
new create(env: Env) =>
c = C
var x: (C | None) = None
try
  c = (x as C; consume c)
end