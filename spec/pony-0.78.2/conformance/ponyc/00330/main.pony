use "cdefine:FOO=1" if linux
use "cdefine:FOO=2" if windows
use "cdefine:FOO=3" if osx
actor Main
  new create(env: Env) => None