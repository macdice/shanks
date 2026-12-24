class Foo
class Bar
  let f: Foo box
  new create(f': Foo box) => f = f'
  fun get_f(): Foo val =>
    let b: this->(Bar box) = this
    recover val b.f end
