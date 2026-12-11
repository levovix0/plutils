import std/[syncio, assertions, options]
import plugins
import ".." / ".." / "models" / [tags, nimony_tags]



proc findTag(s: string): TagEnum =
  ## TagEnum entry named `s` ("TagId" suffix stripped), InvalidTagId if none.
  for x in TagEnum.low..TagEnum.high:
    if ($x)[0..^6] == s:
      return x
  result = InvalidTagId


proc atomAdd(name: string): string =
  ## NifKind atom `name` mapped to its `add*` emit, "" when not an atom.
  result = ""
  for x in NifKind.low..NifKind.high:
    if $x == name:
      case x
      of Ident: result = "addIdent"
      of StrLit: result = "addStrLit"
      of IntLit: result = "addIntLit"
      of UIntLit: result = "addUIntLit"
      of FloatLit: result = "addFloatLit"
      of CharLit: result = "addCharLit"
      of DotToken: result = "addEmptyNode"
      else: discard


proc specialAdd(name: string): string =
  ## DSL prefix form (`lit`, `tree`, ...) mapped to its `add*` emit, "" when not special.
  result = ""
  if name == "lit": result = "addLit"
  elif name == "tree": result = "addTree"
  elif name == "ident": result = "addIdent"
  elif name == "symUse": result = "addSymUse"
  elif name == "symDef": result = "addSymDef"
  elif name == "Empty": result = "addEmptyNode"


proc trNode*(n: var NifCursor, o: var NifBuilder, builder: NifCursor, li: Option[NifCursor])


proc emitInfo(o: var NifBuilder; li: Option[NifCursor]) =
  ## Emits the line info argument: `li` when given, else `NoLineInfo`.
  if li.isSome:
    o.addSubtree li.get
  else:
    o.addIdent "NoLineInfo"


proc emitOne(o: var NifBuilder, builder: NifCursor, fname: string, arg: NifCursor, li: Option[NifCursor]) =
  ## `(fname builder arg [info])` — info omitted for `addTree`.
  o.withTree CallX, NoLineInfo:
    o.addIdent fname
    o.addSubtree builder
    o.addSubtree arg
    if fname != "addTree":
      emitInfo o, li


proc emitAddEmpty(o: var NifBuilder, builder: NifCursor, li: Option[NifCursor]) =
  ## `(addEmptyNode builder info)`
  o.withTree CallX, NoLineInfo:
    o.addIdent "addEmptyNode"
    o.addSubtree builder
    emitInfo o, li


proc emitAddVal(n: var NifCursor, o: var NifBuilder, builder: NifCursor, fname: string, li: Option[NifCursor]) =
  ## `(fname builder arg [info])` per remaining child of `n`; advances `n`.
  while n.hasMore:
    emitOne o, builder, fname, n, li
    skip n


proc emitOpen(o: var NifBuilder, builder: NifCursor, tagName: string, li: Option[NifCursor]) =
  ## `(openTree builder "tag" info)`
  o.withTree CallX, NoLineInfo:
    o.addIdent "openTree"
    o.addSubtree builder
    o.addStrLit tagName
    emitInfo o, li


proc emitClose(o: var NifBuilder; builder: NifCursor) =
  ## `(closeTree builder)`
  o.withTree CallX, NoLineInfo:
    o.addIdent "closeTree"
    o.addSubtree builder


proc trTreeChildren(n: var NifCursor, o: var NifBuilder, builder: NifCursor) =
  ## Translates tree children; a `(stmts ...)` child is a block body whose
  ## children flatten into the tree (`Stmts(x): z` parse shape).
  while n.hasMore:
    if n.kind == TagLit and n.stmtKind == StmtsS:
      var inner = firstChild(n)
      trTreeChildren inner, o, builder
      skip n
    else:
      trNode n, o, builder, none[NifCursor]()


proc trCallNode(n: var NifCursor, o: var NifBuilder, builder: NifCursor, li: Option[NifCursor]) =
  ## Call/cmd DSL node; advances `n`.
  var c = firstChild(n)

  # `{li} node [block...]`: cmd whose head is `(curly li)`
  if c.kind == TagLit and c.exprKind == CurlyX:
    let liCur = firstChild(c)
    skip c                        # -> wrapped node
    if c.kind == TagLit and (c.exprKind == CallX or c.exprKind == CmdX):
      let head = firstChild(c)
      if head.kind == Ident:
        let sp = specialAdd(head.strVal)
        let adder = if sp.len > 0: sp else: atomAdd(head.strVal)
        if adder.len > 0:
          var args = firstChild(c)
          skip args
          if adder == "addEmptyNode":
            emitAddEmpty o, builder, some(liCur)
          else:
            emitAddVal args, o, builder, adder, some(liCur)
          skip n
          return
        let tag = findTag(head.strVal)
        if tag != InvalidTagId:
          emitOpen o, builder, TagData[tag][0], some(liCur)
          var args = firstChild(c)
          skip args
          trTreeChildren args, o, builder   # node's own children
          skip c                            # past the wrapped node
          trTreeChildren c, o, builder      # trailing siblings flatten in
          emitClose o, builder
          skip n
          return
      # unknown call under {li}: keep verbatim, siblings as statements
      var node = c
      o.takeTree node
      while c.hasMore:
        trNode c, o, builder, some(liCur)
      skip n
      return
    # bare node after {li}
    trNode c, o, builder, some(liCur)
    while c.hasMore:
      trNode c, o, builder, some(liCur)
    skip n
    return

  # plain call/cmd
  let head = c
  if head.kind == Ident:
    let sp = specialAdd(head.strVal)
    if sp.len > 0:
      skip c
      if sp == "addEmptyNode":
        emitAddEmpty o, builder, li
      else:
        emitAddVal c, o, builder, sp, li
      skip n
      return
    let adder = atomAdd(head.strVal)
    if adder.len > 0:
      skip c
      if adder == "addEmptyNode":
        emitAddEmpty o, builder, li
      else:
        emitAddVal c, o, builder, adder, li
      skip n
      return
    let tag = findTag(head.strVal)
    if tag != InvalidTagId:
      skip c
      emitOpen o, builder, TagData[tag][0], li
      trTreeChildren c, o, builder
      emitClose o, builder
      skip n
      return
  
  # other: keep as is
  o.takeTree n


proc trDotNode(n: var NifCursor, o: var NifBuilder, builder: NifCursor, li: Option[NifCursor]) =
  ## `x.lit` method syntax (`(dot x field)`); advances `n`.
  var c = firstChild(n)
  let arg = c  # first child: the value
  skip c  # -> field
  if c.kind == Ident:
    let sp = specialAdd(c.strVal)
    if sp.len > 0:
      emitOne o, builder, sp, arg, li
      skip n
      return
  o.takeTree n


proc trNode*(n: var NifCursor, o: var NifBuilder, builder: NifCursor, li: Option[NifCursor]) =
  ## Translates one DSL node into builder emit calls; advances `n`.
  if n.kind == Ident:
    if n.strVal == "Empty":
      emitAddEmpty o, builder, li
      skip n
      return
    let tag = findTag(n.strVal)
    if tag != InvalidTagId:
      # bare tag name: an empty tree node (`Stmts Discard Empty`)
      emitOpen o, builder, TagData[tag][0], li
      emitClose o, builder
      skip n
      return
    o.takeTree n
    return
  if n.kind != TagLit:
    o.takeTree n
    return

  case n.stmtKind
  of StmtsS:
    # keep the block, translate its body
    o.openTree cast[TagId](StmtsS), n.info
    var inner = firstChild(n)
    while inner.hasMore:
      trNode inner, o, builder, none[NifCursor]()
    o.closeTree()
    skip n
  of IfS, WhenS:
    o.openTree cast[TagId](n.stmtKind), n.info
    var inner = firstChild(n)
    while inner.hasMore:
      case inner.otherKind
      of ElifU:
        o.openTree cast[TagId](ElifU), inner.info
        o.takeTree inner  # cond stays as is
        trNode inner, o, builder, none[NifCursor]()
        o.closeTree()
      of ElseU:
        o.openTree cast[TagId](ElseU), inner.info
        trNode inner, o, builder, none[NifCursor]()
        o.closeTree()
      else:
        o.takeTree inner
    o.closeTree()
    skip n
  of CaseS:
    o.openTree cast[TagId](CaseS), n.info
    var inner = firstChild(n)
    o.takeTree inner  # scrutinee stays as is
    while inner.hasMore:
      case inner.otherKind
      of OfU:
        o.openTree cast[TagId](OfU), inner.info
        o.takeTree inner  # ranges stay as is
        trNode inner, o, builder, none[NifCursor]()
        o.closeTree()
      of ElseU:
        o.openTree cast[TagId](ElseU), inner.info
        trNode inner, o, builder, none[NifCursor]()
        o.closeTree()
      else:
        o.takeTree inner
    o.closeTree()
    skip n
  of WhileS:
    o.openTree cast[TagId](WhileS), n.info
    var inner = firstChild(n)
    o.takeTree inner  # cond stays as is
    trNode inner, o, builder, none[NifCursor]()
    o.closeTree()
    skip n
  of ForS:
    o.openTree cast[TagId](ForS), n.info
    var inner = firstChild(n)
    o.takeTree inner  # iter
    o.takeTree inner  # vars
    trNode inner, o, builder, none[NifCursor]()
    o.closeTree()
    skip n
  else:
    case n.exprKind
    of CallX, CmdX:
      trCallNode n, o, builder, li
    of DotX:
      trDotNode n, o, builder, li
    else:
      o.takeTree n


var n = loadPluginInput()
let name = pluginName(n)
var args = callArgs(n)
assert args.hasMore, "expected DSL arguments"


if name == "addAst":
  # (addAst <builder-expr> <body>) - emits into the caller's builder
  let builder = args
  var body = args
  skip body
  assert body.hasMore, "addAst needs a body"
  var result = createTree()
  result.withTree StmtsS, body.info:
    trNode body, result, builder, none[NifCursor]()
  saveTree result

elif name == "buildAst":
  # (buildAst <body>) - creates a fresh builder and return it
  var body = args
  let tmp = genSym()
  let lbl = genSym()
  var builderTree = createTree()
  builderTree.addSymUse tmp, NoLineInfo
  let builder = snapshot(builderTree)
  var result = createTree()
  result.withTree BlockS, body.info:
    result.addSymDef lbl, NoLineInfo
    result.withTree StmtsS, body.info:
      result.withTree VarS, NoLineInfo:
        result.addSymDef tmp, NoLineInfo
        result.addEmptyNode3()
        result.withTree CallX, NoLineInfo:
          result.addIdent "createTree"
      trNode body, result, builder, none[NifCursor]()
      result.withTree CallX, NoLineInfo:
        result.addIdent "ensureMove"
        result.addSymUse tmp, NoLineInfo
  saveTree result

else:
  saveTree errorTree("unexpected syntax", n)
