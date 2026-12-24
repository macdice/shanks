class iso C
actor Main
var c: C
new create(env: Env) =>
c = C
try
  c = (try error else error end; consume c)
end