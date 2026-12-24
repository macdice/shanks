interface ShadowWarrior
  fun boo(): String =>
    let name: String = "abc"
    name
class X is ShadowWarrior
  fun name(): String => "X"