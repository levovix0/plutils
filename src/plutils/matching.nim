import plugins

template matchAst*(n: NifCursor, cond: untyped): bool {.plugin: "plugins/matchAst.nim".}
template matchAst*(caseBody: untyped): untyped {.plugin: "plugins/matchAst.nim".}


when isMainModule:
  import std/[syncio]
  var b = createTree()
  b.withTree AsgnS, NoLineInfo:
    b.addIdent "a"
    b.addIntLit 69

  block:
    if b.snapshot.matchAst Asgn[Ident@name, IntLit@val]:
      echo name.strVal, " = ", val.intVal

  block:
    matchAst case b.snapshot
    of Asgn[Ident@name, IntLit@val]:
      echo name.strVal, " = ", val.intVal
    of Call[Ident@name]:
      echo "call ", name.strVal
    else:
      echo "no match"

  block:
    matchAst case b.snapshot
    of Call[Ident@name]:
      echo "call ", name.strVal
    else:
      echo "no match"

