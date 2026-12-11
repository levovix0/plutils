import plugins
export plugins

template addAst*(n: var NifBuilder, body: untyped) {.plugin: "plugins/buildAst.nim".}
template buildAst*(body: untyped): NifBuilder {.plugin: "plugins/buildAst.nim".}


## ── Line-info-carrying atom appends ───
## The raw `add*` appenders above pair with the internal `appendInfo`;
## these one-call forms append the value and its line info together,
## so generated AST-builder code can name the info at the call site.
## `addLit` is the type-generic form over the literal kinds.

proc addLit*(t: var NifBuilder; s: string; info: LineInfo) =
  ## Appends a string literal with line info.
  t.addStrLit s
  t.appendLineInfo info

proc addLit*(t: var NifBuilder; v: BiggestInt; info: LineInfo) =
  ## Appends a signed integer literal with line info.
  t.addIntLit v
  t.appendLineInfo info

proc addLit*(t: var NifBuilder; v: BiggestUInt; info: LineInfo) =
  ## Appends an unsigned integer literal with line info.
  t.addUIntLit v
  t.appendLineInfo info

proc addLit*(t: var NifBuilder; v: BiggestFloat; info: LineInfo) =
  ## Appends a float literal with line info.
  t.addFloatLit v
  t.appendLineInfo info

proc addLit*(t: var NifBuilder; c: char; info: LineInfo) =
  ## Appends a char literal with line info.
  t.addCharLit c
  t.appendLineInfo info

proc addIdent*(t: var NifBuilder; s: string; info: LineInfo) =
  ## Appends an identifier with line info.
  t.addIdent s
  t.appendLineInfo info

proc addStrLit*(t: var NifBuilder; s: string; info: LineInfo) =
  ## Appends a string literal with line info (same as `addLit` for strings).
  t.addStrLit s
  t.appendLineInfo info

proc addIntLit*(t: var NifBuilder; v: BiggestInt; info: LineInfo) =
  ## Appends a signed integer literal with line info.
  t.addIntLit v
  t.appendLineInfo info

proc addUIntLit*(t: var NifBuilder; v: BiggestUInt; info: LineInfo) =
  ## Appends an unsigned integer literal with line info.
  t.addUIntLit v
  t.appendLineInfo info

proc addFloatLit*(t: var NifBuilder; v: BiggestFloat; info: LineInfo) =
  ## Appends a float literal with line info.
  t.addFloatLit v
  t.appendLineInfo info

proc addCharLit*(t: var NifBuilder; c: char; info: LineInfo) =
  ## Appends a char literal with line info.
  t.addCharLit c
  t.appendLineInfo info

proc addLit*(o: var NifBuilder, v: bool, li = NoLineInfo) =
  ## NIF has no bool literal: emit the `true`/`false` identifiers
  if v:
    o.addIdent "true", li
  else:
    o.addIdent "false", li

proc addTree*(o: var NifBuilder, n: NifCursor) =
  ## the standard `addTree` appends a builder; this one appends a cursor
  o.addSubtree n


when isMainModule:
  import std/[syncio]

  var nb = createTree()
  nb.addIdent "a"
  let n = snapshot nb

  var b = buildAst Asgn do:
    tree n
    Par:
      {n.info} Call("foo".ident):
        lit 69
      {n.info} lit 42

  var b2 = createTree()
  b2.addAst:
    Stmts Discard Empty

  echo renderTree b

