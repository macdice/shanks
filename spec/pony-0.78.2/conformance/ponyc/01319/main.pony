interface A
  fun ref get_b(): B
interface B
  fun ref get_a(): A
class ConcreteA is A
  new create() => None
  fun ref get_b(): B => ConcreteB
class ConcreteB is B
  new create() => None
  fun ref get_a(): A => ConcreteA
actor Main
  new create(env: Env) =>
    let a: A = ConcreteA
    let b: B = ConcreteB