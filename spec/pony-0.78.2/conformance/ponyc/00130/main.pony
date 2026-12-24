class iso Inner
  new iso create() => None
class Container[A: Inner #any]
  var inner: A
  new create(inner': A) => inner = consume inner'
  fun get_2(): this->A => let tmp = inner; consume tmp
actor Main
  new create(env: Env) =>
    let o = Container[Inner iso](Inner)
    let i_2 : Inner tag = o.get_2()