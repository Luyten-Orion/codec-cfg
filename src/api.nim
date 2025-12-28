import std/[
  strutils,
  tables,
  sequtils,
  hashes # Import hashes to ensure distinct type hashing works
]
import codec_cfg/[
  grammar,
  types
]

const NonIdentChars = AllChars - grammar.IdentChars

type
  CfgRootHandle* = ref object
    ctx*: ref CfgCtx

  CfgSectionHandle* = ref object
    root: CfgRootHandle
    idx: CfgSectionIdx

  CfgKeyHandle* = ref object
    root: CfgRootHandle
    sectionIdx: CfgSectionIdx
    pairIdx: CfgPairIdx

template resolve(root: CfgRootHandle, idx: CfgStrIdx): string =
  root.ctx[][idx]

func safeEscape(s: string): string =
  result = newStringOfCap(s.len + (s.len shr 3))
  for c in s:
    case c
    of '\n': result.add("\\\n")
    of '\r': result.add("\\\r")
    of '\t': result.add("\\\t")
    of '\f': result.add("\\\f")
    of '\b': result.add("\\\b")
    of '\\': result.add("\\\\")
    of '"':  result.add("\\\"")
    else:
      if c < ' ' or c == '\x7F': result.add(r"\x" & toHex(ord(c), 2))
      else: result.add(c)

proc `[]`*(root: CfgRootHandle, sectionName: string): CfgSectionHandle =
  var foundIdx = -1
  
  for i in countdown(root.ctx[].nodes.high, 0):
    let node = root.ctx[].nodes[i]
    if node.kind == cnkSection and root.resolve(node.name) == sectionName:
      foundIdx = i
      break
  
  if foundIdx == -1:
    raise newException(KeyError, "Section not found: " & sectionName)

  CfgSectionHandle(root: root, idx: CfgSectionIdx(foundIdx))

proc getKeyHandle*(sec: CfgSectionHandle, keyName: string): CfgKeyHandle =
  if sec.root.ctx[].sectionMap.hasKey(sec.idx):
    for pairIdx in sec.root.ctx[].sectionMap[sec.idx]:
      let node = sec.root.ctx[].nodes[pairIdx.int]
      if node.kind == cnkTombstone: continue
      
      if sec.root.resolve(node.key) == keyName:
        return CfgKeyHandle(
          root: sec.root, 
          sectionIdx: sec.idx, 
          pairIdx: pairIdx 
        )

  raise newException(KeyError, "Key '" & keyName & "' not found in section.")

proc value*(handle: CfgKeyHandle): string =
  let node = handle.root.ctx[].nodes[handle.pairIdx.int]
  handle.root.resolve(node.value)

proc `[]`*(root: CfgRootHandle, section, key: string): string =
  try:
    root[section].getKeyHandle(key).value
  except KeyError:
    ""

proc `value=`*(handle: CfgKeyHandle, value: string) =
  let valIdx = handle.root.ctx[].getOrAddStr(value)
  handle.root.ctx[].nodes[handle.pairIdx.int].value = valIdx

proc `[]=`*(root: CfgRootHandle, section, key, value: string) =
  # We cannot use getKeyHandle here directly because we might need to create
  # the section OR the key if they don't exist.
  
  var secHandle: CfgSectionHandle
  try:
    secHandle = root[section]
  except KeyError:
    # Create section
    root.ctx[].addSection(section)
    secHandle = CfgSectionHandle(root: root, idx: root.ctx[].currentSection)

  try:
    let handle = secHandle.getKeyHandle(key)
    handle.value = value
  except KeyError:
    # Create key
    let keyIdx = root.ctx[].getOrAddStr(key)
    let valIdx = root.ctx[].getOrAddStr(value)
    root.ctx[].nodes.add CfgNode(kind: cnkPair, key: keyIdx, value: valIdx)
    let newPairIdx = CfgPairIdx(root.ctx[].nodes.high)
    
    if not root.ctx[].sectionMap.hasKey(secHandle.idx):
      root.ctx[].sectionMap[secHandle.idx] = @[]
    root.ctx[].sectionMap[secHandle.idx].add(newPairIdx)

proc `[]`*(sec: CfgSectionHandle, key: string): string =
  try:
    sec.getKeyHandle(key).value
  except KeyError:
    ""

proc `[]=`*(sec: CfgSectionHandle, key: string, value: string) =
  try:
    let handle = sec.getKeyHandle(key)
    handle.value = value
  except KeyError:
    let keyIdx = sec.root.ctx[].getOrAddStr(key)
    let valIdx = sec.root.ctx[].getOrAddStr(value)
    
    sec.root.ctx[].nodes.add CfgNode(kind: cnkPair, key: keyIdx, value: valIdx)
    let newPairIdx = CfgPairIdx(sec.root.ctx[].nodes.high)
    
    if not sec.root.ctx[].sectionMap.hasKey(sec.idx):
      sec.root.ctx[].sectionMap[sec.idx] = @[]
    sec.root.ctx[].sectionMap[sec.idx].add(newPairIdx)

func del*(root: CfgRootHandle, section: string) =
  for idx, node in root.ctx[].nodes.mpairs:
    if node.kind == cnkSection and root.resolve(node.name) == section:
      node.kind = cnkTombstone
      if root.ctx[].sectionMap.hasKey(CfgSectionIdx(idx)):
        for pairIdx in root.ctx[].sectionMap[CfgSectionIdx(idx)]:
          root.ctx[].nodes[pairIdx.int].kind = cnkTombstone

proc del*(section: CfgSectionHandle, key: string) =
  var seqMap = addr section.root.ctx[].sectionMap[section.idx]
  var indexToRemove = -1
  
  for i, nodeIdx in seqMap[]:
    if section.root.ctx[].nodes[nodeIdx.int].kind == cnkTombstone: continue

    let nodeKey = section.root.resolve(section.root.ctx[].nodes[nodeIdx.int].key)
    if nodeKey == key:
      section.root.ctx[].nodes[nodeIdx.int] = CfgNode(kind: cnkTombstone)
      indexToRemove = i
      break
  
  if indexToRemove != -1:
    seqMap[].delete(indexToRemove)

proc `$`*(root: CfgRootHandle): string =
  var logicalOrder: OrderedTable[string, seq[int]] 
  
  for i, node in root.ctx[].nodes:
    if node.kind == cnkSection:
      let secName = root.resolve(node.name)
      if not logicalOrder.hasKey(secName):
        logicalOrder[secName] = @[]
      
      if root.ctx[].sectionMap.hasKey(CfgSectionIdx(i)):
        for pairIdx in root.ctx[].sectionMap[CfgSectionIdx(i)]:
          if root.ctx[].nodes[pairIdx.int].kind != cnkTombstone:
            logicalOrder[secName].add(pairIdx.int)

  for secName, pairIndices in logicalOrder:
    if secName.len > 0: result &= "[" & secName & "]\n"
    for idx in pairIndices:
      let node = root.ctx[].nodes[idx]
      let k = root.resolve(node.key)
      let v = root.resolve(node.value)
      
      if node.kind == cnkFlag: result &= "--"
      result &= k
      if v.len > 0:
        result &= "="
        if v.contains(NonIdentChars): result &= "\"" & safeEscape(v) & "\""
        else: result &= v
      result &= "\n"
    if pairIndices.len > 0: result &= "\n"