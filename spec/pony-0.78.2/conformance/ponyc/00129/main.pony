class iso Inner
  new iso create() => None
class Container[A: Inner #any]
  var inner: A
  new create(inner': A) => inner = consume inner'
  fun get_1(): this->A => inner
actor Main
  new create(env: Env) =>
    let o = Container[Inner iso](Inner)
    let i_1 : Inner tag = o.get_1()