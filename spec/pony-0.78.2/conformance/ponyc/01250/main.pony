interface Foo
  fun name(): String => "Foo"
class Bar is Foo
  new create() =>
    let f = {(name: String): String => name}