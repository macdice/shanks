class iso C
actor Main
new create(env: Env) =>
var c = C
try
  let d = consume c
  c = consume d
  error
end
