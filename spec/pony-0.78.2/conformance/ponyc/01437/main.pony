class iso C
actor Main
new create(env: Env) =>
var c = C
try
  c = (try error else error end; consume c)
end