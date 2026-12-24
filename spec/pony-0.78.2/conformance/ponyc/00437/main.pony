class A
  fun m() => None
trait Cell[X]
  fun get(): X
actor Main
  fun foo[X: Any #read](cell: Cell[X]) =>
    iftype X <: A #read
    then cell.get().m()
    end
  new create(env: Env) => None