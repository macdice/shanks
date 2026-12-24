class Foo
  var data: U64 = 0
class Holder
  let a: Foo iso = Foo
  let b: Foo iso = Foo
  fun box bad() =>
    match (a, b)
    | (let x: this->Foo iso, let y: this->Foo iso) => None
    end
actor Main
  new create(env: Env) => None