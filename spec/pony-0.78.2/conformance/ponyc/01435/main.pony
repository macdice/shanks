class iso C
actor Main
new create(env: Env) =>
var c = C
try
  c = consume c
  error
end
