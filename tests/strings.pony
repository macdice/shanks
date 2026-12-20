actor Main
  new create(env: Env) =>
    let s = "Hello, Pony world"
    env.out.print(s.size().string())
    env.out.print(s.upper() + " / " + s.lower())
    env.out.print(s.substring(7, 11))
    env.out.print(s.substring(-5))
    try env.out.print(s.find("o")?.string() + " " + s.find("o", 0, 2)?.string()) end
    env.out.print(s.contains("Pony").string() + " " + s.contains("pony").string())
    env.out.print(s.count("o").string())
    env.out.print(",".join(s.split(" ").values()))
    env.out.print("|".join("a::b::c".split_by("::").values()))
    let t = "  padded  ".clone()
    t.strip()
    env.out.print("[" + t + "]")
    let r = "abc".reverse()
    env.out.print(r)
    let m = String
    m.append("x")
    m.push('y')
    m.append("z")
    env.out.print(m + " " + m.size().string())
    try env.out.print(m(1)?.string()) end
    env.out.print("ab" * 3)
    env.out.print("-".repeat_str(4, "+"))
    env.out.print(("apple" < "banana").string() + " " + ("b" == "b").string())
    try env.out.print(("42".u8()? + 1).string()) end
    try "300".u8()? else env.out.print("300 does not fit in U8") end
    try env.out.print("0xff".u32()?.string()) end
    try env.out.print("2.5".f64()?.string()) end
    let rep = "one two two".clone()
    rep.replace("two", "2")
    env.out.print(rep)
    env.out.print("héllo".size().string() + " " + "héllo".codepoints().string())
    for rune in "añ".runes() do env.out.print(rune.string()) end
    env.out.print("café".at("caf").string())
    env.out.print("x".compare("x").string())
    env.out.print(String.from_array(['h'; 'i']))
    env.out.print(true.string() + " " + None.string())
    env.out.print("tab\there \"quoted\" \\")
    env.out.print("""
      Triple quoted
        keeps relative indent
      """)
