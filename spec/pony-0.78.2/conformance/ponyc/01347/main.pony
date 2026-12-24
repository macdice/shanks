type BS is (String | Array[U8] val)
primitive Checker
  fun apply[S: BS box = BS box](xs: S, ys: S): Bool => true
actor Main
  new create(env: Env) =>
    let expected: Array[U8] val = [as U8: 1; 2; 3]
    var received: Array[U8] iso = recover iso [as U8: 4; 5; 6] end
    Checker(expected, consume received)
