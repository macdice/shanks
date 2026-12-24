interface box FnBox[A, B]
  fun apply(a: A): B ?
interface ref FnRef[A, B]
  fun ref apply(a: A): B ?
type Fn[A, B] is (FnBox[A, B] box | FnRef[A, B] ref)

actor Main
  new create(env: Env) => None
  fun bar[A, B, F: Fn[A, B]](f: F) =>
    object ref
      fun ref foo(a: A) ? =>
        iftype F <: FnBox[A, B] box then f(consume a)?
        elseif F <: FnRef[A, B] ref then f(consume a)?
        else error
        end
    end
