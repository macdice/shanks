actor Main
  new create(env: Env) => None
  fun flatten[A: Array[Array[A]] #read](arrayin: Array[Array[A]])
    : Array[A]
  =>
    let rv: Array[A] = Array[A]
    for f in arrayin.values() do
      for g in f.values() do
        rv.push(g)
      end
    end
    rv