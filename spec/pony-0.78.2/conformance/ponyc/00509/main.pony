interface Runnable
  fun apply(): None
class Foo
  let _data: String ref
  new create() => _data = String
  fun tag _test(): Runnable =>
    object is Runnable
      fun apply() => let x = _data
    end