class TestClass
  var x: USize = 0
actor Main
  let my_test_class: TestClass = TestClass
  new create(env: Env) => None
  fun test() =>
    my_test_class.x = 1