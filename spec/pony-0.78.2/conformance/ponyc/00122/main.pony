class C
class D
type CA is C
type DA is D
actor Main
  new create(env: Env) =>
    let ca: CA = C
    let da: DA = D
    if ca is da then None end