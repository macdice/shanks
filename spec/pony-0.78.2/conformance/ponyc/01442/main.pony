class iso C
actor Main
var c: C
new create(env: Env) =>
c = C
try
  c = consume c
  error
end
