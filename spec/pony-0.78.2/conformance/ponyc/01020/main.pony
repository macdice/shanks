trait T
class iso C is T
actor Main
new create(env: Env) =>
var c: T = C
var d = C
try
  c = c as C
  let e = consume d
else
  let e = consume d
end