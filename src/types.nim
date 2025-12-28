import std/[
  tables,
  hashes
]

type
  CfgStrIdx* = distinct int
  CfgSectionIdx* = distinct int
  CfgPairIdx* = distinct int

  CfgNodeKind* = enum
    cnkSection
    cnkPair
    cnkFlag
    cnkComment
    cnkTombstone

  CfgNode* = object
    case kind*: CfgNodeKind
    of cnkSection:
      name*: CfgStrIdx
    of cnkPair, cnkFlag:
      key*: CfgStrIdx
      value*: CfgStrIdx
    of cnkComment:
      comment*: CfgStrIdx
    of cnkTombstone:
      discard

  CfgCtx* = object
    nodes*: seq[CfgNode]
    currentSection*: CfgSectionIdx
    sectionMap*: Table[CfgSectionIdx, seq[CfgPairIdx]]
    strPool*: seq[string]
    parseComments*: bool

  CfgGroups* = enum
    cgSection
    cgKey
    cgValue
    cgComment
    cgStringTmp
    cgEscTmp

func getOrAddStr*(ctx: var CfgCtx, str: string): CfgStrIdx =
  let idx = ctx.strPool.find(str)
  if idx == -1:
    ctx.strPool.add(str)
    result = CfgStrIdx(ctx.strPool.high)
  else:
    result = CfgStrIdx(idx)

proc `==`*(a, b: CfgStrIdx): bool {.borrow.}
proc `==`*(a, b: CfgSectionIdx): bool {.borrow.}
proc `==`*(a, b: CfgPairIdx): bool {.borrow.}

proc hash*(x: CfgStrIdx): Hash {.borrow.}
proc hash*(x: CfgSectionIdx): Hash {.borrow.}
proc hash*(x: CfgPairIdx): Hash {.borrow.}

proc `==`*(a, b: CfgNode): bool =
  if a.kind != b.kind: return false
  case a.kind
  of cnkSection:
    a.name == b.name
  of cnkPair, cnkFlag:
    a.key == b.key and a.value == b.value
  of cnkComment:
    a.comment == b.comment
  of cnkTombstone:
    true

proc addSection*(ctx: var CfgCtx, name: string) =
  ctx.nodes.add CfgNode(kind: cnkSection, name: getOrAddStr(ctx, name))
  ctx.currentSection = CfgSectionIdx(ctx.nodes.high)
  if not ctx.sectionMap.hasKey(ctx.currentSection):
    ctx.sectionMap[ctx.currentSection] = @[]

proc addPair*(ctx: var CfgCtx, key: string, value = "") =
  ctx.nodes.add CfgNode(kind: cnkPair, key: getOrAddStr(ctx, key), value: getOrAddStr(ctx, value))
  if not ctx.sectionMap.hasKey(ctx.currentSection):
    ctx.sectionMap[ctx.currentSection] = @[]
  ctx.sectionMap[ctx.currentSection].add CfgPairIdx(ctx.nodes.high)

proc addFlag*(ctx: var CfgCtx, name: string, value = "") =
  ctx.nodes.add CfgNode(kind: cnkFlag, key: getOrAddStr(ctx, name), value: getOrAddStr(ctx, value))
  if not ctx.sectionMap.hasKey(ctx.currentSection):
    ctx.sectionMap[ctx.currentSection] = @[]
  ctx.sectionMap[ctx.currentSection].add CfgPairIdx(ctx.nodes.high)

proc addComment*(ctx: var CfgCtx, comment: string) =
  ctx.nodes.add CfgNode(kind: cnkComment, comment: getOrAddStr(ctx, comment))

proc `init`*(T: typedesc[CfgCtx]): T =
  result = T(
    strPool: @[""],
    nodes: @[CfgNode(kind: cnkSection, name: CfgStrIdx(0))],
    currentSection: CfgSectionIdx(0),
  )
  result.sectionMap[CfgSectionIdx(0)] = @[]

func `[]`*(ctx: CfgCtx, idx: CfgStrIdx): string = ctx.strPool[idx.int]