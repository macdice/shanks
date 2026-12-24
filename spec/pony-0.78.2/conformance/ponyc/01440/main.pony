class Wumpus
  var hunger: USize = 0
  fun ref self(): Wumpus => this
actor Main
new create(env: Env) =>
let a: (Wumpus | None) = Wumpus
try
  (a as Wumpus).hunger = 1
end
let b: (Wumpus | None) = Wumpus
try
  (b as Wumpus).self().hunger = 2
end