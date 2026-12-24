interface Foo
  fun apply(): USize => 42
class Bar is Foo
  new create() =>
    match USize(10)
    | let apply: USize => None
    end