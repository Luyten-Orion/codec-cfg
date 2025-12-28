import std/[strutils, setutils, tables]
import sigil
import sigil/codex
import sigil/combinators
import codec_cfg/types

export types

type
  RB = RuleBuilder[CfgCtx, CfgGroups, char, true]
  PCfgCtx* = ParserCtx[CfgCtx, CfgGroups, char, true]
  CfgAbsorbProc* = AbsorbProc[CfgCtx, CfgGroups, char, true]

const
  IdentChars* = {
    'a'..'z', 'A'..'Z', '0'..'9', '_', '\x80'..'\xFF', '.', '/', '\\', '-'
  }

  EscapeChars* = {
    'n': '\n', 'r': '\r', 'c': '\c', 'l': '\l', 't': '\t', 'f': '\f',
    'a': '\a', 'b': '\b', 'v': '\v', '"': '"', '\\': '\\'
  }.toTable

  EscapeCharSet = toSet(EscapeChars.keys)  

# Transmute
func flattenAtoms(ctx: var PCfgCtx, stack: var seq[seq[char]]): bool =
  result = true
  var res: seq[char]
  for i in stack: res.add(i)
  stack.setLen(0)
  stack = @[res]

func mutSimpleEscToStr(ctx: var PCfgCtx, stack: var seq[seq[char]]): bool =
  if stack.len == 0: return
  let
    startAtom = stack.pop()
    startChar = startAtom[0].toLowerAscii()
  if startChar in EscapeChars:
    ctx.channels[cgStringTmp].add @[EscapeChars[startChar]]
    return true

func mutHexEscToStr(ctx: var PCfgCtx, stack: var seq[seq[char]]): bool =
  if stack.len == 0: return
  let startAtom = stack.pop()
  ctx.channels[cgStringTmp].add @[parseHexInt(startAtom[0] & startAtom[1]).char]

func mutDecEscToStr(ctx: var PCfgCtx, stack: var seq[seq[char]]): bool =
  if stack.len == 0: return
  let startAtom = stack.pop()
  var s = startAtom.join("")
  let val = parseInt(s)
  if val > 255: return false
  ctx.channels[cgStringTmp].add @[val.char]
  return true

func moveChannel(dest: static CfgGroups): TransmuteProc[CfgCtx, CfgGroups, char, true] =
  return proc(ctx: var PCfgCtx, stack: var seq[seq[char]]): bool {.nimcall.} =
    # 'stack' here is the source channel (because we call transmute on source)
    if stack.len == 0: return false
    for payload in stack:
      ctx.channels[dest].add(payload)
    stack.setLen(0)
    return true

# Absorb actions
func consumeComment(ctx: var PCfgCtx): bool =
  if ctx.channels[cgComment].len > 1:
    raise newException(ValueError, "Expected exactly one comment in channel")

  result = true
  let comment = ctx.channels[cgComment].pop()
  if not ctx.ext.parseComments: return
  var value = newStringOfCap(comment.len)
  for i in comment: value.add(i)
  ctx.ext.addComment(value)

func consumeSection(ctx: var PCfgCtx): bool =
  if ctx.channels[cgSection].len > 1:
    raise newException(ValueError, "Expected exactly one section in channel")
  result = true
  let section = ctx.channels[cgSection].pop().join("")
  ctx.ext.addSection(section)

func consumePairOrFlag(isPair: static bool): CfgAbsorbProc =
  result = proc(ctx: var PCfgCtx): bool {.nimcall.} =
    if ctx.channels[cgKey].len > 1:
      raise newException(ValueError, "Expected exactly one key in channel")
    result = true
    let
      key = ctx.channels[cgKey].pop().join("")
      value =
        if ctx.channels[cgValue].len > 1:
          raise newException(ValueError, "Expected exactly one value in channel")
        elif ctx.channels[cgValue].len == 1: ctx.channels[cgValue].pop().join("")
        else: ""

    when isPair: ctx.ext.addPair(key, value)
    else: ctx.ext.addFlag(key, value)

const
  ws = RB.match({' ', '\t'})
  nl = RB.match('\n') or chain(
    RB.match('\r'),
    RB.match('\n').optional()
  )

  comment = chain(
    RB.match({'#', ';'}),
    RB.noMatch({'\n', '\r'})
      .many0()
      .siphon(cgComment)
  ).absorb(consumeComment)

  escCharSimple = chain(
    RB.match('\\'),
    RB.match(EscapeCharSet)
      .siphon(cgEscTmp)
      .transmute(cgEscTmp, mutSimpleEscToStr)
  )

  escCharHex = chain(
    RB.match('\\'),
    RB.match('x'),
    chain(RB.match(HexDigits), RB.match(HexDigits))
      .siphon(cgEscTmp)
      .transmute(cgEscTmp, mutHexEscToStr)
  )

  escCharDec = chain(
    RB.match('\\'),
    fork(
      RB.match(Digits) and RB.match(Digits) and RB.match(Digits),
      RB.match(Digits) and RB.match(Digits),
      RB.match(Digits)
    ).siphon(cgEscTmp).transmute(cgEscTmp, mutDecEscToStr)
  )

  strChar = RB.noMatch({'"', '\\', '\n', '\r'}).many1().siphon(cgStringTmp)

  stringP = chain(
    RB.match('"'),
    fork(strChar, escCharSimple, escCharHex, escCharDec).many0(),
    RB.match('"').errorLabel("Unterminated string literal")
  ).transmute(cgStringTmp, flattenAtoms)

func phrase(p: RB, group: CfgGroups): RB =
  chain(
    ws.many0(), # Skip preceding whitespace
    # Now we can siphon the phrase (including spaces)
    chain(p, many0(ws.many1() and p)).siphon(group),
    ws.many0(), # Skip trailing whitespace
  )

const
  keyP = fork(
    stringP.transmute(cgStringTmp, moveChannel(cgKey)),
    RB.match(IdentChars).many1().phrase(cgKey)
  )

  valP = fork(
    stringP.transmute(cgStringTmp, moveChannel(cgValue)),
    RB.match(IdentChars).many1().phrase(cgValue)
  )

  secP = chain(
    RB.match('['),
    keyP.transmute(cgKey, moveChannel(cgSection)),
    RB.match(']')
  ).absorb(consumeSection)

  assign = ws.many0() and RB.match({'=', ':'}) and ws.many0()

  valSuffix = fork(
    chain(assign, valP),
    reject(assign).errorLabel("Expected a value after assignment")
  )

  pairP = chain(
    keyP,
    valSuffix
  ).absorb(consumePairOrFlag(true))

  flagP = chain(
    RB.match("--"),
    keyP,
    valSuffix
  ).absorb(consumePairOrFlag(false))

  lineContent = fork(
    secP,
    flagP,
    pairP,
    comment
  )

  line = chain(
    ws.many0(),
    lineContent,
    ws.many0(),
    nl.many1() or RB.notAny()
  )

  cfg* = RB.define("Cfg", line.many0())