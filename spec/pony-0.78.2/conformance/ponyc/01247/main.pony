interface Foo
  fun apply(): USize => 42
class Bar is Foo
  new create(apply: {(): USize}) => None