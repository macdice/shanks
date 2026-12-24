class Foo
  var x: String ref = String
  fun iso bar(): String iso^ =>
    let s = recover String end
    x = s
   consume s
  fun ref foo(): String iso^ =>
    let s = recover String end
    let y: Foo iso = Foo
    y.x = s
    consume s