class iso C
actor Main
var c: C
new create(env: Env) =>
c = C
try
  let d = consume c
  c = consume d
  error
end
