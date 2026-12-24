trait T
  fun alias[X: Any iso](x: X!): X^
class C is T
  fun alias[X: Any tag](x: X!): X^ => x
