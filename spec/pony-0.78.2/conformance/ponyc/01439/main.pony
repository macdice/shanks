class iso C
actor Main
new create(env: Env) =>
var c = C
var x: (C | None) = None
try
  c = (x as C; consume c)
end