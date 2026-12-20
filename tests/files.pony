use "files"

actor Main
  new create(env: Env) =>
    let auth = FileAuth(env.root)
    let dir = try FilePath.mkdtemp(auth, "shanks-test")? else return end
    try
      let path = dir.join("notes.txt")?
      match CreateFile(path)
      | let f: File =>
        f.print("first line")
        f.write("second ")
        f.print("line")
        f.dispose()
      end
      env.out.print("exists: " + path.exists().string())
      match OpenFile(path)
      | let f: File =>
        env.out.print("size: " + f.size().string())
        for line in f.lines() do
          env.out.print("> " + line)
        end
        f.seek_start(6)
        env.out.print("read: " + f.read_string(4))
      end
      let missing = dir.join("missing.txt")?
      match OpenFile(missing)
      | let e: FileErrNo => env.out.print("missing: " + (e is FileError).string())
      end
      env.out.print(Path.base("/a/b/c.txt") + " " + Path.base("c.txt", false) + " " +
        Path.dir("/a/b/c.txt") + " " + Path.ext("c.txt") + " " + Path.join("a/b", "../c"))
      path.remove()
      env.out.print("removed: " + (not path.exists()).string())
    end
    dir.remove()
