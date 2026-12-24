actor Main
new create(env:Env val) =>
let f : Foo iso = recover Foo end
(consume f).b = recover Bar end
let x:Foo tag = consume f
class Foo
var b: Bar iso
new create() =>
b = recover Bar end
class Bar
new create() => None
