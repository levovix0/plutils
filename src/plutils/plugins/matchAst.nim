import std/[syncio, assertions, tables, options]
import plugins
import ".." / ".." / "models" / [tags, nimony_tags]

type
  Scope = object
    nSym: SymId
    usedVariables: seq[string]


proc `[]`(n: NifCursor; i: int): NifCursor =
  ## Cursor at child `i` of the compound node `n`.
  assert n.kind == TagLit, "a typed view needs a compound node"
  result = firstChild(n)
  var k = 0
  while k < i:
    skip result
    inc k

proc `[]`(r: Replacer; i: int): NifCursor =
  r.getCursor[i]


proc trSimpleNodeCond(n: NifCursor, o: var NifBuilder, scope: var Scope) =
  let s = n.strVal

  if s == "Any":
    o.withTree DotX, n.info:
      o.addSymUse scope.nSym, NoLineInfo
      o.addIdent "hasMore"
    return

  for x in NifKind.low..NifKind.high:
    if $x == s:
      o.withTree InfixX, n.info:
        o.addIdent "and"
        o.withTree DotX, n.info:
          o.addSymUse scope.nSym, NoLineInfo
          o.addIdent "hasMore"
        o.withTree InfixX, n.info:
          o.addIdent "=="
          o.withTree DotX, NoLineInfo:
            o.addSymUse scope.nSym, NoLineInfo
            o.addIdent "kind"
          o.addIdent s
      return
  
  for x in TagEnum.low..TagEnum.high:
    if ($x)[0..^6] == s:
      o.withTree InfixX, n.info:
        o.addIdent "and"
        o.withTree DotX, n.info:
          o.addSymUse scope.nSym, NoLineInfo
          o.addIdent "hasMore"
        o.withTree InfixX, n.info:
          o.addIdent "and"
          o.withTree InfixX, n.info:
            o.addIdent "=="
            o.withTree DotX, NoLineInfo:
              o.addSymUse scope.nSym, NoLineInfo
              o.addIdent "kind"
            o.addIdent "TagLit"
          o.withTree InfixX, n.info:
            o.addIdent "=="
            o.withTree DotX, NoLineInfo:
              o.addSymUse scope.nSym, NoLineInfo
              o.addIdent:
                if rawTagIsNimonyExpr(x): "exprKind"
                elif rawTagIsNimonyType(x): "typeKind"
                elif rawTagIsNimonyStmt(x): "stmtKind"
                else: "otherKind"
            o.addIdent:
              if rawTagIsNimonyExpr(x): s & "X"
              elif rawTagIsNimonyType(x): s & "T"
              elif rawTagIsNimonyStmt(x): s & "S"
              else: s & "U"
      return


proc trNodeCond(n: var NifCursor, o: var NifBuilder, toplevel: var NifBuilder, scope: var Scope, alias: Option[string]) =
  if n.kind == Ident:
    if alias.isSome:
      o.withTree InfixX, n.info:
        o.addIdent "and"
        trSimpleNodeCond(n, o, scope)
        o.withTree ExprX, NoLineInfo:
          o.withTree AsgnS, NoLineInfo:
            o.addIdent alias.get
            o.addSymUse scope.nSym, NoLineInfo
          o.addIdent "true"
    else:
      trSimpleNodeCond(n, o, scope)
  
  elif (
    var inner = NifCursor()
    var childs = newSeq[NifCursor]()
    var b_match_at = false
    let n_match_at = n
    block match_at:
      if n.kind == TagLit and n.exprKind == AtX:
        n = firstChild(n)
      else: break match_at
      
      if n.kind == Ident:
        inner = n
        skip n
      else: break match_at

      while n.hasMore:
        childs.add n
        skip n
      b_match_at = true
    n = n_match_at
    b_match_at
  ):
    let condRes = genSym()
    let savedN = genSym()
    let matchBlock = genSym()
    o.withTree StmtsS, NoLineInfo:
      o.withTree VarS, NoLineInfo:
        o.addSymDef condRes, NoLineInfo
        o.addEmptyNode3()
        o.addIdent "false"
      o.withTree VarS, NoLineInfo:
        o.addSymDef savedN, NoLineInfo
        o.addEmptyNode3()
        o.addSymUse scope.nSym, NoLineInfo
      
      o.withTree BlockS, NoLineInfo:
        o.addSymDef matchBlock, NoLineInfo
        o.withTree StmtsS, NoLineInfo:
          # head
          o.withTree IfS, inner.info:
            o.withTree ElifU, NoLineInfo:
              trSimpleNodeCond(inner, o, scope)
              o.withTree AsgnS, NoLineInfo:
                o.addSymUse scope.nSym, NoLineInfo
                o.withTree CallX, NoLineInfo:
                  o.addIdent "firstChild"
                  o.addSymUse scope.nSym, NoLineInfo
            o.withTree ElseU, inner.info:
              o.withTree BreakS, NoLineInfo:
                o.addSymUse matchBlock, NoLineInfo
          
          # childs
          for childN in childs:
            var child = childN
            o.withTree IfS, child.info:
              o.withTree ElifU, NoLineInfo:
                trCond(child, o, toplevel, scope)
                o.withTree CallX, NoLineInfo:
                  o.addIdent "skip"
                  o.addSymUse scope.nSym, NoLineInfo
              o.withTree ElseU, child.info:
                o.withTree BreakS, NoLineInfo:
                  o.addSymUse matchBlock, NoLineInfo
          
          # end of childs
          o.withTree IfS, inner.info:
            o.withTree ElifU, NoLineInfo:
              o.withTree DotX, NoLineInfo:
                o.addSymUse scope.nSym, NoLineInfo
                o.addIdent "hasMore"
              o.withTree BreakS, NoLineInfo:
                o.addSymUse matchBlock, NoLineInfo

          # if we got gere, we matched!
          o.withTree AsgnS, inner.info:
            o.addSymUse condRes, NoLineInfo
            o.addIdent "true"
            
          if alias.isSome:
            o.withTree AsgnS, NoLineInfo:
              o.addIdent alias.get
              o.addSymUse savedN, NoLineInfo
      
      o.withTree AsgnS, NoLineInfo:
        o.addSymUse scope.nSym, NoLineInfo
        o.addSymUse savedN, NoLineInfo
      o.addSymUse condRes, NoLineInfo
  
  else:
    o.addTree errorTree("unexpected syntax", n)


proc trCond(n: var NifCursor, o: var NifBuilder, toplevel: var NifBuilder, scope: var Scope) =
  if (
    var inner = NifCursor()
    var alias = ""
    var b_match_alias = false
    let n_match_alias = n
    block match_alias:
      if n.kind == TagLit and n.exprKind == InfixX:
        n = firstChild(n)
      else: break match_alias
      
      if n.kind == Ident and n.strVal == "@":
        skip n
      else: break match_alias
      
      if n.hasMore:
        inner = n
        skip n
      else: break match_alias

      if n.kind == Ident:
        alias = n.strVal
        skip n
      else: break match_alias
      
      if n.hasMore:
        break match_alias
      b_match_alias = true
    n = n_match_alias
    b_match_alias
  ):
    if alias notin scope.usedVariables:
      scope.usedVariables.add alias
      toplevel.withTree VarS, NoLineInfo:
        toplevel.addIdent alias
        toplevel.addEmptyNode3()
        toplevel.withTree CallS, NoLineInfo:
          toplevel.addIdent "NifCursor"
    trNodeCond inner, o, toplevel, scope, some alias
  
  else:
    trNodeCond n, o, toplevel, scope, none[string]()



proc translateCase*(caseBody: NifCursor): NifBuilder =
  ## Implements the `matchAst case n of Pat: body ... else: body` form.
  ## Each `of` branch becomes an `elif` whose condition is the compiled
  ## pattern; branch bodies and the `else` body are copied verbatim.
  result = createTree()
  var toplevel = createTree()
  var branches = createTree()
  let nSym = genSym()
  var scope = Scope(nSym: nSym)

  var c = caseBody
  if c.stmtKind != CaseS:
    return errorTree("expected a case expression", c)

  var scrutinee = c[0]

  toplevel.withTree StmtsS, caseBody.info:
    toplevel.withTree VarS, NoLineInfo:
      toplevel.addSymDef nSym, NoLineInfo
      toplevel.addEmptyNode3()
      toplevel.addSubtree scrutinee

  # All branches must be compiled before `toplevel` is emitted: `trCond`
  # declares the `@alias` variables in it as a side effect.
  var branch = c[1]
  while branch.hasMore:
    case branch.otherKind
    of OfU:
      var ranges = branch[0]
      var pat = ranges[0]
      var body = branch[1]
      var post = createTree()
      trCond(pat, post, toplevel, scope)
      branches.withTree ElifU, branch.info:
        branches.addTree post
        branches.addSubtree body
    of ElseU:
      branches.withTree ElseU, branch.info:
        branches.addSubtree branch[0]
    else:
      return errorTree("unexpected case branch syntax" & $branch.otherKind, branch)
    skip branch

  result.withTree StmtsS, caseBody.info:
    result.addTree toplevel
    result.withTree IfS, caseBody.info:
      result.addTree branches


proc translate*(val, cond: NifCursor): NifBuilder =
  result = createTree()
  var cond = cond
  var toplevel = createTree()
  var post = createTree()
  let nSym = genSym()
  var scope = Scope(nSym: nSym)

  toplevel.withTree StmtsS, cond.info:
    toplevel.withTree VarS, NoLineInfo:
      toplevel.addSymDef nSym, NoLineInfo  # todo: report that without NoLineInfo it is "ambigious call"
      toplevel.addEmptyNode3()
      toplevel.addSubtree val
  trCond(cond, post, toplevel, scope)

  result.withTree StmtsS, cond.info:
    result.addTree toplevel
    result.addTree post



var n = loadPluginInput()
var second = n[1]
skip second
if second.hasMore:
  saveTree translate(n[1], n[2])
else:
  saveTree translateCase(n[1])
