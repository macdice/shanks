trait Concrete
fun hello(env: Env) =>
env.out.print("hello")
trait Abstract1
fun hello(env: Env)
actor Main is (Abstract1 & Concrete)
new create(env: Env) =>
hello(env)