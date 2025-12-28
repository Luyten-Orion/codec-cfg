import std/[strutils, sequtils]
import sigil
import sigil/codex
import sigil/sigvm
import sigil/combinators
import sigil/sigir/compiler

# Access private symbols
import codec_cfg/grammar {.all.} 
import codec_cfg/types
import codec_cfg/api

# --- Test Harness ---
func resolve(ctx: CfgCtx, s: CfgStrIdx): string = ctx[s]

func `$`(s: seq[seq[char]]): string =
  # Debug printer for channel contents
  result = "["
  for i, seqC in s:
    if i > 0: result.add ", "
    result.add "\"" & cast[string](seqC) & "\""
  result.add "]"

proc testRun(rule: RB, input: string): VmResult =
  var ctx = PCfgCtx()
  ctx.ext = CfgCtx.init()
  ctx.ext.parseComments = true
  
  # Wrap rule to make it compile-ready
  let tmpRule = RB.define("Test", rule)
  let glyph = compile(tmpRule)
  
  result = run(glyph, @input, ctx, debug = false)

proc testRunCtx(rule: RB, input: string): PCfgCtx =
  var ctx = PCfgCtx()
  ctx.ext = CfgCtx.init()
  ctx.ext.parseComments = true
  
  let tmpRule = RB.define("Test", rule)
  let glyph = compile(tmpRule)
  
  let res = run(glyph, @input, ctx)
  if not res.success:
    echo "\n[FAILURE] Input: ", input.escape
    echo "Expected: ", res.expectedTerminals
    echo "Found: ", res.foundTerminal
    echo "Index: ", res.furthestFailureIdx
    quit(1)
  return ctx

template assertMatch(rule: RB, input: string) =
  let res = testRun(rule, input)
  if not res.success:
    echo "[FAIL] Expected match for: ", input.escape
    echo "       Got error: ", res.expectedTerminals
    quit(1)

template assertNoMatch(rule: RB, input: string) =
  let res = testRun(rule, input)
  if res.success:
    echo "[FAIL] Expected NO match for: ", input.escape
    quit(1)

# --- Tests ---

echo "Starting component tests..."

block Whitespace:
  assertMatch(ws, " ")
  assertMatch(ws, "\t")
  assertNoMatch(ws, "A")
  assertNoMatch(ws, "\n")
  echo "  [OK] Whitespace"

block Newline:
  assertMatch(nl, "\n")
  assertMatch(nl, "\r")
  assertMatch(nl, "\r\n")
  assertNoMatch(nl, " ")
  echo "  [OK] Newline"

block Escapes:
  # Simple
  var ctx = testRunCtx(escCharSimple, "\\n")
  doAssert ctx.channels[cgStringTmp][0] == @['\n']

  # Hex
  ctx = testRunCtx(escCharHex, "\\x41")
  doAssert ctx.channels[cgStringTmp][0] == @['A']

  # Dec
  ctx = testRunCtx(escCharDec, "\\065")
  doAssert ctx.channels[cgStringTmp][0] == @['A']
  echo "  [OK] Escapes"

block Strings:
  # Check if flattenAtoms works correctly
  var ctx = testRunCtx(stringP, "\"hello\"")
  doAssert ctx.channels[cgStringTmp].len == 1
  doAssert cast[string](ctx.channels[cgStringTmp][0]) == "hello"

  # Check escaped string flattening
  ctx = testRunCtx(stringP, "\"Line\\nBreak\"")
  doAssert cast[string](ctx.channels[cgStringTmp][0]) == "Line\nBreak"

  assertNoMatch(stringP, "\"Unterminated")
  echo "  [OK] Strings"

block Phrases:
  # ident phrases capture logic
  let p = RB.match(grammar.IdentChars).many1().phrase(cgKey)
  
  # "foo  bar" -> inner spaces preserved, outer stripped
  var ctx = testRunCtx(p, "  foo  bar  ")
  let captured = ctx.channels[cgKey]
  
  # Crucial check: Is this one chunk or fragmented?
  doAssert captured.len == 1, "Phrase fragmented: " & $captured
  doAssert cast[string](captured[0]) == "foo  bar"
  echo "  [OK] Phrases"

block Keys:
  # Bare key
  var ctx = testRunCtx(keyP, "bare_key")
  doAssert cast[string](ctx.channels[cgKey][0]) == "bare_key"

  # Quoted key
  ctx = testRunCtx(keyP, "\"quoted key\"")
  doAssert cast[string](ctx.channels[cgKey][0]) == "quoted key"
  
  echo "  [OK] Keys"

block Sections:
  var ctx = testRunCtx(secP, "[SectionA]")
  doAssert ctx.ext.nodes.len == 2 # Root + SectionA
  doAssert ctx.ext.resolve(ctx.ext.nodes[1].name) == "SectionA"
  echo "  [OK] Sections"

block Assignments:
  assertMatch(assign, "=")
  assertMatch(assign, " : ")
  assertNoMatch(assign, "-") # Should fail
  echo "  [OK] Assignments"

block Pairs:
  var ctx = testRunCtx(pairP, "key = value")
  let node = ctx.ext.nodes[^1]
  doAssert ctx.ext.resolve(node.key) == "key"
  doAssert ctx.ext.resolve(node.value) == "value"

  # The Global Key Case
  ctx = testRunCtx(pairP, "globalKey = \"globalValue\"")
  let node2 = ctx.ext.nodes[^1]
  doAssert ctx.ext.resolve(node2.key) == "globalKey"
  doAssert ctx.ext.resolve(node2.value) == "globalValue"
  echo "  [OK] Pairs"

block Lines:
  # 1. Standard line with newline
  var ctx = testRunCtx(line, "key=val\n")
  doAssert ctx.ext.nodes[^1].kind == cnkPair

  # 2. EOF Line (No Newline)
  # If this fails, `notAny()` or the `line` rule structure is broken
  echo "  Testing EOF Line..."
  let res = testRun(line, "eofKey=eofVal")
  if not res.success:
    echo "  [FAIL] EOF Line failed. Parser cannot handle lines without trailing newline."
    echo "  Expected: ", res.expectedTerminals
    echo "  Failure Index: ", res.furthestFailureIdx
    quit(1)
  else:
    # Double check it actually parsed the data
    # (We can't easily extract ctx from testRun helper, re-running)
    ctx = testRunCtx(line, "eofKey=eofVal")
    let k = ctx.ext.resolve(ctx.ext.nodes[^1].key)
    if k != "eofKey":
      echo "  [FAIL] EOF Line matched but produced wrong key: ", k
      quit(1)

  # 3. Just whitespace then EOF
  assertMatch(line, "   ")
  
  echo "  [OK] Lines"

echo "\nAll component tests passed."