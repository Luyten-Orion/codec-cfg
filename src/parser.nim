import sigil
import sigil/codex
import sigil/sigvm
import sigil/sigir/compiler

import codec_cfg/[
  grammar,
  types,
  api
]

export types, api

const CfgGlyph = compile(cfg)

proc parseCfg*(input: string, parseComments = false): CfgRootHandle =
  ## Parses a CFG/INI string and returns the CfgCtx.
  
  var ctx = PCfgCtx()
  ctx.ext = CfgCtx.init()
  ctx.ext.parseComments = parseComments
  
  # Sigil char parsers consume seq[char] (atoms)
  let inputSeq = @input 

  let res = run(CfgGlyph, inputSeq, ctx)
  
  if not res.success:
    var msg = "Parse failed at index " & $res.furthestFailureIdx
    if res.foundTerminal != "":
      msg.add ", found " & res.foundTerminal
    if res.expectedTerminals.len > 0:
      msg.add ", expected one of: " & $res.expectedTerminals
    raise newException(ValueError, msg)
    
  result = CfgRootHandle(ctx: new(CfgCtx))
  result.ctx[] = ctx.ext