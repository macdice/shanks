trait T
class iso C is T
actor Main
new create(env: Env) =>
let c: (T | C) = C
let d = C
try
  let e = (consume d) as C
else
  let f = consume d
end