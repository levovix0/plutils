import std/[syncio]
import plugins

var n = loadReplacer()
echo renderNode n.getCursor
var n2 = firstChild(n.getCursor)
n2.skip()
n.replace Any, n2
saveReplacer n

