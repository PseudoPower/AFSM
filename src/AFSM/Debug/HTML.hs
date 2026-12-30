{-# LANGUAGE BangPatterns #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  AFSM.Debug.HTML
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016-2026
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  portable
--
-- Zero-dependency, completely offline, single-file interactive HTML + SVG
-- time-travel circuit debugger.
--
-- Combines:
--
-- * Structural netlist extraction ('extractNetlist') with deterministic
--   left-to-right topological layering (handling feedback cycles cleanly).
-- * Static causality summary ('analyzeCausality') and circuit metrics
--   ('circuitStats').
-- * Multi-branch delta-compressed execution traces ('CircuitTrace') from
--   either live/counterfactual runs ("AFSM.Trace") or formal model-checking
--   counterexamples ("AFSM.Verify").
--
-- The generated HTML file embeds no external scripts, CDNs, or stylesheets
-- and opens directly in any modern browser.
-----------------------------------------------------------------------------

module AFSM.Debug.HTML
  ( -- * Positioned Circuit Graph Representation
    GraphNode(..)
  , GraphEdge(..)
  , CircuitGraph(..)
  , extractCircuitGraph

    -- * Offline Single-File HTML Rendering
  , renderDebugHTML
  , renderDebugHTMLBytes
  , writeDebugHTML
  ) where

import Data.Aeson (FromJSON(..), ToJSON(..), (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BL8
import qualified Data.List as List
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import AFSM.Circuit
import AFSM.Circuit.Causality (CausalityReport(..), analyzeCausality)
import AFSM.Trace

--------------------------------------------------------------------------------
-- Positioned Circuit Graph Data Model
--------------------------------------------------------------------------------

-- | A positioned node ready for SVG rendering in the interactive debugger.
data GraphNode = GraphNode
  { gnId           :: !String
  , gnKind         :: !String
  , gnLabel        :: !String
  , gnComponentKey :: !(Maybe String)
  , gnLayer        :: !Int
  , gnLane         :: !Int
  } deriving (Eq, Show)

instance ToJSON GraphNode where
  toJSON n = Aeson.object
    [ Key.fromString "id"           .= gnId n
    , Key.fromString "kind"         .= gnKind n
    , Key.fromString "label"        .= gnLabel n
    , Key.fromString "componentKey" .= gnComponentKey n
    , Key.fromString "layer"        .= gnLayer n
    , Key.fromString "lane"         .= gnLane n
    ]

instance FromJSON GraphNode where
  parseJSON = Aeson.withObject "GraphNode" $ \obj -> do
    nid   <- obj .:  Key.fromString "id"
    kind  <- obj .:  Key.fromString "kind"
    lbl   <- obj .:  Key.fromString "label"
    mKey  <- obj .:? Key.fromString "componentKey"
    layer <- obj .:  Key.fromString "layer"
    lane  <- obj .:  Key.fromString "lane"
    pure (GraphNode nid kind lbl mKey layer lane)

-- | A directed edge ready for SVG rendering.
data GraphEdge = GraphEdge
  { geFrom  :: !String
  , geTo    :: !String
  , geStyle :: !String
  , geLabel :: !(Maybe String)
  } deriving (Eq, Show)

instance ToJSON GraphEdge where
  toJSON e = Aeson.object
    [ Key.fromString "from"  .= geFrom e
    , Key.fromString "to"    .= geTo e
    , Key.fromString "style" .= geStyle e
    , Key.fromString "label" .= geLabel e
    ]

instance FromJSON GraphEdge where
  parseJSON = Aeson.withObject "GraphEdge" $ \obj -> do
    f <- obj .:  Key.fromString "from"
    t <- obj .:  Key.fromString "to"
    s <- obj .:  Key.fromString "style"
    l <- obj .:? Key.fromString "label"
    pure (GraphEdge f t s l)

-- | Complete positioned topology and static metadata for a 'CircuitF'.
data CircuitGraph = CircuitGraph
  { cgSchemaHash :: !String
  , cgCausalSafe :: !Bool
  , cgIssues     :: ![String]
  , cgNodes      :: ![GraphNode]
  , cgEdges      :: ![GraphEdge]
  } deriving (Eq, Show)

instance ToJSON CircuitGraph where
  toJSON g = Aeson.object
    [ Key.fromString "schemaHash" .= cgSchemaHash g
    , Key.fromString "causalSafe" .= cgCausalSafe g
    , Key.fromString "issues"     .= cgIssues g
    , Key.fromString "nodes"      .= cgNodes g
    , Key.fromString "edges"      .= cgEdges g
    ]

instance FromJSON CircuitGraph where
  parseJSON = Aeson.withObject "CircuitGraph" $ \obj -> do
    h   <- obj .: Key.fromString "schemaHash"
    cs  <- obj .: Key.fromString "causalSafe"
    iss <- obj .: Key.fromString "issues"
    ns  <- obj .: Key.fromString "nodes"
    es  <- obj .: Key.fromString "edges"
    pure (CircuitGraph h cs iss ns es)

--------------------------------------------------------------------------------
-- Deterministic Layered Layout Over Netlist
--------------------------------------------------------------------------------

nodeKindTag :: NetNodeKind -> String
nodeKindTag PrimNode     = "prim"
nodeKindTag MooreNode    = "moore"
nodeKindTag PureNode     = "pure"
nodeKindTag JunctionNode = "junction"
nodeKindTag LoopNode     = "loop"

edgeStyleTag :: NetEdgeStyle -> String
edgeStyleTag SolidEdge    = "solid"
edgeStyleTag ChoiceEdge   = "choice"
edgeStyleTag FeedbackEdge = "feedback"

-- | Extract a positioned 'CircuitGraph' from any 'CircuitF' AST using
-- longest-path layering over non-feedback edges.
extractCircuitGraph :: CircuitF f a b -> CircuitGraph
extractCircuitGraph circuit =
  let (rawNodes, rawEdges) = extractNetlist circuit
      cReport = analyzeCausality circuit
      inNode  = NetNode "in" JunctionNode "in" Nothing
      outNode = NetNode "out" JunctionNode "out" Nothing
      allIds  = "in" : map nnId rawNodes ++ ["out"]
      fwdEdges = [ (neFrom e, neTo e) | e <- rawEdges, neStyle e /= FeedbackEdge ]
      -- Compute longest-path layer index (bounded by node count to guard cycles)
      maxIter  = length allIds + 1
      initLayers = Map.fromList (( "in", 0 ) : [ (nid, 0) | nid <- map nnId rawNodes ++ ["out"] ])
      layers0  = relax maxIter fwdEdges initLayers
      maxInternal = foldr (\n acc -> max acc (Map.findWithDefault 0 (nnId n) layers0)) 0 rawNodes
      outLayer = max (maxInternal + 1) (Map.findWithDefault 1 "out" layers0)
      layers   = Map.insert "out" outLayer layers0
      -- Assign deterministic lane indices per layer preserving structural order
      orderedRaw =
        (inNode, "terminal")
          : [ (n, nodeKindTag (nnKind n)) | n <- rawNodes ]
          ++ [(outNode, "terminal")]
      (positioned, _) = List.foldl' (placeNode layers) ([], Map.empty) orderedRaw
      gEdges =
        [ GraphEdge (neFrom e) (neTo e) (edgeStyleTag (neStyle e)) (neLabel e)
        | e <- rawEdges
        ]
  in CircuitGraph
       { cgSchemaHash = circuitSchemaHash circuit
       , cgCausalSafe = crSafe cReport
       , cgIssues     = map showIssue (crIssues cReport)
       , cgNodes      = reverse positioned
       , cgEdges      = gEdges
       }
  where
    showIssue i = show i

    relax :: Int -> [(String, String)] -> Map String Int -> Map String Int
    relax 0 _ m = m
    relax !k edges m =
      let (changed, m') = List.foldl' stepRelax (False, m) edges
      in if changed then relax (k - 1) edges m' else m'

    stepRelax (chg, m) (u, v) =
      let lu = Map.findWithDefault 0 u m
          lv = Map.findWithDefault 0 v m
      in if lu + 1 > lv
           then (True, Map.insert v (lu + 1) m)
           else (chg, m)

    placeNode layers (acc, laneCounts) (NetNode nid _ lbl mKey, kindStr) =
      let lyr  = Map.findWithDefault 0 nid layers
          lane = Map.findWithDefault 0 lyr laneCounts
          gn   = GraphNode nid kindStr lbl mKey lyr lane
      in (gn : acc, Map.insert lyr (lane + 1) laneCounts)

--------------------------------------------------------------------------------
-- Safe JSON Embedding & Self-Contained Offline HTML Renderer
--------------------------------------------------------------------------------

escapeHTMLText :: String -> String
escapeHTMLText = concatMap esc
  where
    esc '&' = "&amp;"
    esc '<' = "&lt;"
    esc '>' = "&gt;"
    esc '"' = "&quot;"
    esc c   = [c]

-- | Escape @<@ and @>@ as RFC-8259 JSON Unicode escapes (@\\u003c@, @\\u003e@)
-- so embedded JSON strings containing @</script>@ or @<!--@ can never break out
-- of an inline @<script type="application/json">@ element while remaining
-- 100% valid JSON for both @JSON.parse@ and @aeson@.
escapeScriptJSON :: String -> String
escapeScriptJSON = concatMap esc
  where
    esc '<' = "\\u003c"
    esc '>' = "\\u003e"
    esc c   = [c]

-- | Render a completely self-contained offline interactive HTML time-travel
-- circuit debugger combining topology, causality report, and multi-branch trace.
renderDebugHTML :: String -> CircuitF f a b -> CircuitTrace -> String
renderDebugHTML pageTitle circuit trace =
  let graph = extractCircuitGraph circuit
      payloadVal = Aeson.object
        [ Key.fromString "title" .= pageTitle
        , Key.fromString "graph" .= graph
        , Key.fromString "trace" .= trace
        ]
      payloadStr = escapeScriptJSON (BL8.unpack (Aeson.encode payloadVal))
      safeTitle  = escapeHTMLText pageTitle
  in unlines
       [ "<!DOCTYPE html>"
       , "<html lang=\"en\">"
       , "<head>"
       , "  <meta charset=\"utf-8\" />"
       , "  <meta name=\"viewport\" content=\"width=device-width, initial-scale=1\" />"
       , "  <title>" ++ safeTitle ++ " — AFSM Time-Travel Circuit Debugger</title>"
       , "  <style>"
       , debuggerCSS
       , "  </style>"
       , "</head>"
       , "<body>"
       , "  <div class=\"app\">"
       , "    <header class=\"topbar\">"
       , "      <div class=\"brand\">"
       , "        <span class=\"pill\">AFSM v0.3</span>"
       , "        <h1 id=\"hdr-title\">" ++ safeTitle ++ "</h1>"
       , "      </div>"
       , "      <div class=\"meta\" id=\"hdr-meta\"></div>"
       , "    </header>"
       , "    <div id=\"violation-banner\" class=\"banner hidden\"></div>"
       , "    <main class=\"workspace\">"
       , "      <section class=\"canvas-pane\">"
       , "        <div class=\"pane-head\">"
       , "          <span>Circuit Topology (click stateful node to inspect)</span>"
       , "          <div class=\"legend\">"
       , "            <span><i class=\"dot dot-prim\"></i>Mealy</span>"
       , "            <span><i class=\"dot dot-moore\"></i>Moore (Delay)</span>"
       , "            <span><i class=\"dot dot-changed\"></i>Changed at Step</span>"
       , "          </div>"
       , "        </div>"
       , "        <div class=\"svg-wrap\">"
       , "          <svg id=\"circuit-svg\" xmlns=\"http://www.w3.org/2000/svg\"></svg>"
       , "        </div>"
       , "      </section>"
       , "      <aside class=\"inspector\">"
       , "        <div class=\"pane-head\">"
       , "          <span>State Inspector</span>"
       , "          <span id=\"step-badge\" class=\"badge\">Step 0</span>"
       , "        </div>"
       , "        <div class=\"io-box\" id=\"io-box\"></div>"
       , "        <div class=\"comp-list\" id=\"comp-list\"></div>"
       , "        <div class=\"detail-box\" id=\"detail-box\"></div>"
       , "      </aside>"
       , "    </main>"
       , "    <footer class=\"timeline\">"
       , "      <div class=\"controls\">"
       , "        <label>Branch: <select id=\"branch-select\"></select></label>"
       , "        <label>Compare: <select id=\"compare-select\"></select></label>"
       , "        <button id=\"btn-prev\" title=\"Previous Step (Left Arrow)\">&larr; Prev</button>"
       , "        <button id=\"btn-play\" title=\"Play / Pause (Space)\">Play</button>"
       , "        <button id=\"btn-next\" title=\"Next Step (Right Arrow)\">Next &rarr;</button>"
       , "      </div>"
       , "      <div class=\"scrubber\">"
       , "        <input id=\"step-slider\" type=\"range\" min=\"0\" max=\"0\" value=\"0\" />"
       , "        <span id=\"step-readout\">0 / 0</span>"
       , "      </div>"
       , "    </footer>"
       , "  </div>"
       , "  <script id=\"afsm-payload\" type=\"application/json\">" ++ payloadStr ++ "</script>"
       , "  <script>"
       , debuggerJS
       , "  </script>"
       , "</body>"
       , "</html>"
       ]

-- | Lazy UTF-8 byte-string variant of 'renderDebugHTML'.
renderDebugHTMLBytes :: String -> CircuitF f a b -> CircuitTrace -> BL.ByteString
renderDebugHTMLBytes title circuit trace = BL8.pack (renderDebugHTML title circuit trace)

-- | Write the self-contained offline HTML circuit debugger to @filePath@.
writeDebugHTML :: FilePath -> String -> CircuitF f a b -> CircuitTrace -> IO ()
writeDebugHTML fp title circuit trace = writeFile fp (renderDebugHTML title circuit trace)

--------------------------------------------------------------------------------
-- Embedded Stylesheet & Zero-Dependency SVG / Timeline Engine
--------------------------------------------------------------------------------

debuggerCSS :: String
debuggerCSS = unlines
  [ ":root { --bg:#0b1020; --panel:#121a2f; --card:#19233d; --border:#273557; --fg:#e6edf7; --muted:#94a3b8; --accent:#38bdf8; --moore:#2dd4bf; --changed:#f59e0b; --danger:#ef4444; --ok:#22c55e; }"
  , "* { box-sizing:border-box; }"
  , "body { margin:0; font-family:ui-sans-serif,system-ui,-apple-system,Segoe UI,Roboto,sans-serif; background:var(--bg); color:var(--fg); }"
  , ".app { display:flex; flex-direction:column; height:100vh; }"
  , ".topbar { display:flex; justify-content:space-between; align-items:center; padding:10px 16px; background:var(--panel); border-bottom:1px solid var(--border); gap:12px; flex-wrap:wrap; }"
  , ".brand { display:flex; align-items:center; gap:10px; }"
  , ".brand h1 { margin:0; font-size:16px; font-weight:600; }"
  , ".pill { background:#1d4ed8; color:#fff; font-size:11px; font-weight:700; padding:2px 8px; border-radius:999px; letter-spacing:.04em; }"
  , ".meta { display:flex; gap:10px; font-size:12px; color:var(--muted); align-items:center; }"
  , ".badge { background:var(--card); border:1px solid var(--border); padding:2px 8px; border-radius:6px; font-size:12px; font-family:ui-monospace,SFMono-Regular,Menlo,monospace; }"
  , ".badge-ok { color:var(--ok); border-color:#14532d; }"
  , ".badge-warn { color:var(--danger); border-color:#7f1d1d; }"
  , ".banner { background:#450a0a; color:#fecaca; border-bottom:1px solid #991b1b; padding:8px 16px; font-size:13px; font-weight:600; }"
  , ".hidden { display:none; }"
  , ".workspace { flex:1; display:grid; grid-template-columns:1fr 390px; min-height:0; }"
  , "@media (max-width:960px) { .workspace { grid-template-columns:1fr; grid-template-rows:1fr 1fr; } }"
  , ".canvas-pane, .inspector { display:flex; flex-direction:column; min-height:0; }"
  , ".canvas-pane { border-right:1px solid var(--border); }"
  , ".pane-head { display:flex; justify-content:space-between; align-items:center; padding:8px 12px; background:#0f172a; border-bottom:1px solid var(--border); font-size:12px; color:var(--muted); }"
  , ".legend { display:flex; gap:10px; align-items:center; }"
  , ".dot { display:inline-block; width:9px; height:9px; border-radius:50%; margin-right:4px; vertical-align:middle; }"
  , ".dot-prim { background:var(--accent); } .dot-moore { background:var(--moore); } .dot-changed { background:var(--changed); }"
  , ".svg-wrap { flex:1; overflow:auto; padding:16px; background:radial-gradient(circle at 1px 1px,#1e293b 1px,transparent 0); background-size:20px 20px; }"
  , "#circuit-svg { min-width:100%; min-height:280px; display:block; }"
  , ".node { cursor:pointer; transition:opacity .15s; }"
  , ".node rect, .node polygon { stroke-width:1.8; }"
  , ".node-terminal rect { fill:#1e293b; stroke:#64748b; rx:14; }"
  , ".node-prim rect { fill:#172554; stroke:var(--accent); }"
  , ".node-moore rect { fill:#134e4a; stroke:var(--moore); }"
  , ".node-pure rect { fill:#1e293b; stroke:#475569; }"
  , ".node-junction polygon { fill:#1e293b; stroke:#64748b; }"
  , ".node-loop polygon { fill:#312e81; stroke:#818cf8; }"
  , ".node-changed rect { stroke:var(--changed) !important; stroke-width:3 !important; filter:drop-shadow(0 0 6px rgba(245,158,11,.55)); }"
  , ".node-selected rect { stroke:#fff !important; stroke-width:2.6 !important; }"
  , ".node text { fill:var(--fg); font-size:12px; text-anchor:middle; dominant-baseline:middle; pointer-events:none; }"
  , ".node .sub { fill:var(--muted); font-size:10px; font-family:ui-monospace,monospace; }"
  , ".edge { fill:none; stroke:#64748b; stroke-width:1.6; }"
  , ".edge-choice { stroke:#a78bfa; stroke-dasharray:5 4; }"
  , ".edge-feedback { stroke:var(--changed); stroke-dasharray:6 3; }"
  , ".edge-lbl { fill:#cbd5e1; font-size:10px; text-anchor:middle; }"
  , ".inspector { background:var(--panel); overflow:auto; }"
  , ".io-box { padding:10px 12px; border-bottom:1px solid var(--border); font-size:12px; display:grid; grid-template-columns:1fr 1fr; gap:8px; }"
  , ".io-card { background:var(--card); border:1px solid var(--border); border-radius:6px; padding:6px 8px; }"
  , ".io-card h4 { margin:0 0 4px 0; font-size:11px; color:var(--muted); text-transform:uppercase; }"
  , ".io-card pre, .detail-box pre { margin:0; font-size:11px; font-family:ui-monospace,SFMono-Regular,Menlo,monospace; white-space:pre-wrap; word-break:break-word; }"
  , ".comp-list { padding:8px 12px; display:flex; flex-direction:column; gap:6px; border-bottom:1px solid var(--border); max-height:42%; overflow:auto; }"
  , ".comp-item { display:flex; justify-content:space-between; align-items:center; padding:6px 9px; background:var(--card); border:1px solid var(--border); border-radius:6px; cursor:pointer; font-size:12px; }"
  , ".comp-item.changed { border-color:var(--changed); background:#2b2112; }"
  , ".comp-item.selected { border-color:var(--accent); }"
  , ".comp-item.diverged { box-shadow:inset 3px 0 0 #f43f5e; }"
  , ".comp-val { color:var(--muted); font-family:ui-monospace,monospace; font-size:11px; max-width:190px; overflow:hidden; text-overflow:ellipsis; white-space:nowrap; }"
  , ".detail-box { padding:10px 12px; font-size:12px; flex:1; overflow:auto; }"
  , ".diff-row { display:grid; grid-template-columns:1fr 1fr; gap:8px; margin-top:8px; }"
  , ".diff-before { background:#2a1618; border:1px solid #7f1d1d; padding:6px; border-radius:6px; }"
  , ".diff-after { background:#11271c; border:1px solid #166534; padding:6px; border-radius:6px; }"
  , ".timeline { background:var(--panel); border-top:1px solid var(--border); padding:10px 16px; display:flex; flex-direction:column; gap:8px; }"
  , ".controls { display:flex; gap:10px; align-items:center; flex-wrap:wrap; font-size:12px; }"
  , "select, button { background:var(--card); color:var(--fg); border:1px solid var(--border); border-radius:6px; padding:4px 10px; font-size:12px; cursor:pointer; }"
  , "button:hover { border-color:var(--accent); }"
  , ".scrubber { display:flex; align-items:center; gap:12px; }"
  , "#step-slider { flex:1; accent-color:var(--accent); }"
  , "#step-readout { font-family:ui-monospace,monospace; font-size:12px; min-width:70px; text-align:right; }"
  ]

debuggerJS :: String
debuggerJS = unlines
  [ "(function(){"
  , "  const data = JSON.parse(document.getElementById('afsm-payload').textContent);"
  , "  const graph = data.graph;"
  , "  const trace = data.trace;"
  , "  const branches = trace.branches || [];"
  , "  let activeBranchIdx = 0;"
  , "  let compareBranchIdx = -1;"
  , "  let currentStep = 0;"
  , "  let selectedKey = (trace.componentKeys && trace.componentKeys[0]) || null;"
  , "  let playTimer = null;"
  , ""
  , "  function deepClone(x){ return JSON.parse(JSON.stringify(x)); }"
  , "  function eqVal(a,b){ return JSON.stringify(a) === JSON.stringify(b); }"
  , "  function fmt(v){ return JSON.stringify(v, null, 2); }"
  , "  function fmtInline(v){ const s = JSON.stringify(v); return s && s.length > 36 ? s.slice(0,33) + '...' : (s || 'null'); }"
  , ""
  , "  function applyDelta(entries, delta){"
  , "    const out = deepClone(entries);"
  , "    if(!delta) return out;"
  , "    for(const [k, chg] of Object.entries(delta.changed || {})) out[k] = chg.after;"
  , "    for(const k of Object.keys(delta.removed || {})) delete out[k];"
  , "    for(const [k, v] of Object.entries(delta.added || {})) out[k] = v;"
  , "    return out;"
  , "  }"
  , ""
  , "  // Precompute snapshots per branch for O(1) scrubbing"
  , "  const branchCache = branches.map(br => {"
  , "    const map = new Map();"
  , "    const frameMap = new Map();"
  , "    let cur = deepClone((br.baseSnapshot && br.baseSnapshot.components) || {});"
  , "    map.set(br.baseStep, cur);"
  , "    for(const f of (br.frames || [])){"
  , "      cur = applyDelta(cur, f.delta);"
  , "      map.set(f.step, cur);"
  , "      frameMap.set(f.step, f);"
  , "    }"
  , "    const maxStep = br.frames && br.frames.length ? br.frames[br.frames.length - 1].step : br.baseStep;"
  , "    return { br, snapshots: map, frames: frameMap, minStep: br.baseStep, maxStep };"
  , "  });"
  , ""
  , "  // Header metadata"
  , "  const metaEl = document.getElementById('hdr-meta');"
  , "  const causalClass = graph.causalSafe ? 'badge badge-ok' : 'badge badge-warn';"
  , "  const causalText = graph.causalSafe ? 'Causal: PROVED SAFE' : 'Causal: ' + graph.issues.length + ' issue(s)';"
  , "  metaEl.innerHTML = `<span class=\"badge\">schema: ${graph.schemaHash}</span><span class=\"${causalClass}\">${causalText}</span><span class=\"badge\">${(trace.componentKeys||[]).length} components</span>`;"
  , ""
  , "  // Populate branch selectors"
  , "  const brSel = document.getElementById('branch-select');"
  , "  const cmpSel = document.getElementById('compare-select');"
  , "  const optNone = document.createElement('option'); optNone.value = '-1'; optNone.textContent = '(none)'; cmpSel.appendChild(optNone);"
  , "  branches.forEach((b, i) => {"
  , "    const parentTxt = b.parent ? ` (fork ${b.parent.branch}@${b.parent.step})` : '';"
  , "    const o1 = document.createElement('option'); o1.value = String(i); o1.textContent = b.name + parentTxt; brSel.appendChild(o1);"
  , "    const o2 = document.createElement('option'); o2.value = String(i); o2.textContent = b.name + parentTxt; cmpSel.appendChild(o2);"
  , "  });"
  , "  if(branches.length > 1){ compareBranchIdx = 1; cmpSel.value = '1'; }"
  , ""
  , "  // Build SVG circuit layout"
  , "  const svg = document.getElementById('circuit-svg');"
  , "  const nodeW = 148, nodeH = 48, colGap = 200, rowGap = 92, padX = 56, padY = 64;"
  , "  const pos = new Map();"
  , "  let maxX = 400, maxY = 240;"
  , "  for(const n of graph.nodes){"
  , "    const x = padX + n.layer * colGap;"
  , "    const y = padY + n.lane * rowGap;"
  , "    pos.set(n.id, { x, y, n });"
  , "    if(x + nodeW + 60 > maxX) maxX = x + nodeW + 60;"
  , "    if(y + nodeH + 80 > maxY) maxY = y + nodeH + 80;"
  , "  }"
  , "  svg.setAttribute('viewBox', `0 0 ${maxX} ${maxY}`);"
  , "  svg.setAttribute('width', String(maxX));"
  , "  svg.setAttribute('height', String(maxY));"
  , ""
  , "  function el(tag, attrs, text){"
  , "    const e = document.createElementNS('http://www.w3.org/2000/svg', tag);"
  , "    for(const [k,v] of Object.entries(attrs || {})) e.setAttribute(k, String(v));"
  , "    if(text !== undefined) e.textContent = text;"
  , "    return e;"
  , "  }"
  , ""
  , "  const defs = el('defs');"
  , "  const marker = el('marker', { id:'arrow', viewBox:'0 0 10 10', refX:9, refY:5, markerWidth:6, markerHeight:6, orient:'auto-start-reverse' });"
  , "  marker.appendChild(el('path', { d:'M 0 1 L 10 5 L 0 9 z', fill:'#64748b' }));"
  , "  defs.appendChild(marker);"
  , "  const markerFb = el('marker', { id:'arrow-fb', viewBox:'0 0 10 10', refX:9, refY:5, markerWidth:6, markerHeight:6, orient:'auto-start-reverse' });"
  , "  markerFb.appendChild(el('path', { d:'M 0 1 L 10 5 L 0 9 z', fill:'#f59e0b' }));"
  , "  defs.appendChild(markerFb);"
  , "  svg.appendChild(defs);"
  , ""
  , "  // Draw edges"
  , "  for(const e of graph.edges){"
  , "    const p1 = pos.get(e.from), p2 = pos.get(e.to);"
  , "    if(!p1 || !p2) continue;"
  , "    const x1 = p1.x + nodeW, y1 = p1.y + nodeH/2;"
  , "    const x2 = p2.x, y2 = p2.y + nodeH/2;"
  , "    let d, lx, ly;"
  , "    if(e.style === 'feedback'){"
  , "      const arcY = Math.min(p1.y, p2.y) - 34;"
  , "      d = `M ${p1.x + nodeW/2} ${p1.y} C ${p1.x + nodeW/2} ${arcY}, ${p2.x + nodeW/2} ${arcY}, ${p2.x + nodeW/2} ${p2.y}`;"
  , "      lx = (p1.x + p2.x + nodeW)/2; ly = arcY + 4;"
  , "    } else {"
  , "      const mx = (x1 + x2)/2;"
  , "      d = `M ${x1} ${y1} C ${mx} ${y1}, ${mx} ${y2}, ${x2} ${y2}`;"
  , "      lx = mx; ly = (y1 + y2)/2 - 6;"
  , "    }"
  , "    const cls = 'edge' + (e.style === 'choice' ? ' edge-choice' : e.style === 'feedback' ? ' edge-feedback' : '');"
  , "    svg.appendChild(el('path', { d, class: cls, 'marker-end': e.style === 'feedback' ? 'url(#arrow-fb)' : 'url(#arrow)' }));"
  , "    if(e.label) svg.appendChild(el('text', { x: lx, y: ly, class:'edge-lbl' }, e.label));"
  , "  }"
  , ""
  , "  // Draw nodes"
  , "  const nodeEls = new Map();"
  , "  for(const n of graph.nodes){"
  , "    const { x, y } = pos.get(n.id);"
  , "    const g = el('g', { class: `node node-${n.kind}` });"
  , "    if(n.kind === 'junction'){"
  , "      const cx = x + nodeW/2, cy = y + nodeH/2, rx = 44, ry = 22;"
  , "      g.appendChild(el('polygon', { points: `${cx},${cy-ry} ${cx+rx},${cy} ${cx},${cy+ry} ${cx-rx},${cy}` }));"
  , "    } else if(n.kind === 'loop'){"
  , "      const cx = x + nodeW/2, cy = y + nodeH/2;"
  , "      g.appendChild(el('polygon', { points: `${x+14},${y} ${x+nodeW-14},${y} ${x+nodeW},${cy} ${x+nodeW-14},${y+nodeH} ${x+14},${y+nodeH} ${x},${cy}` }));"
  , "    } else {"
  , "      g.appendChild(el('rect', { x, y, width:nodeW, height:nodeH, rx:8 }));"
  , "      if(n.kind === 'moore') g.appendChild(el('rect', { x:x+4, y:y+4, width:nodeW-8, height:nodeH-8, rx:5, fill:'none', stroke:'#2dd4bf', 'stroke-width':'1' }));"
  , "    }"
  , "    const titleY = n.componentKey ? y + 18 : y + nodeH/2;"
  , "    g.appendChild(el('text', { x: x + nodeW/2, y: titleY }, n.label));"
  , "    if(n.componentKey){"
  , "      g.appendChild(el('text', { x: x + nodeW/2, y: y + 34, class:'sub' }, n.componentKey));"
  , "      g.addEventListener('click', () => { selectedKey = n.componentKey; renderState(); });"
  , "      nodeEls.set(n.componentKey, g);"
  , "    }"
  , "    svg.appendChild(g);"
  , "  }"
  , ""
  , "  const slider = document.getElementById('step-slider');"
  , "  function syncSliderBounds(){"
  , "    const bc = branchCache[activeBranchIdx];"
  , "    if(!bc) return;"
  , "    slider.min = String(bc.minStep);"
  , "    slider.max = String(bc.maxStep);"
  , "    if(currentStep < bc.minStep) currentStep = bc.minStep;"
  , "    if(currentStep > bc.maxStep) currentStep = bc.maxStep;"
  , "    slider.value = String(currentStep);"
  , "  }"
  , ""
  , "  function renderState(){"
  , "    const bc = branchCache[activeBranchIdx];"
  , "    if(!bc) return;"
  , "    const snap = bc.snapshots.get(currentStep) || {};"
  , "    const frame = bc.frames.get(currentStep) || null;"
  , "    const changedSet = new Set((frame && frame.changedKeys) || []);"
  , "    const cmpBc = compareBranchIdx >= 0 ? branchCache[compareBranchIdx] : null;"
  , "    const cmpSnap = cmpBc ? cmpBc.snapshots.get(currentStep) : null;"
  , ""
  , "    document.getElementById('step-badge').textContent = `Step ${currentStep}`;"
  , "    document.getElementById('step-readout').textContent = `${currentStep} / ${bc.maxStep}`;"
  , "    slider.value = String(currentStep);"
  , ""
  , "    // Violation / note banner"
  , "    const banner = document.getElementById('violation-banner');"
  , "    const note = (frame && frame.note) || (currentStep === bc.maxStep && bc.br.note) || null;"
  , "    if(note){ banner.textContent = note; banner.classList.remove('hidden'); }"
  , "    else { banner.classList.add('hidden'); }"
  , ""
  , "    // Highlight SVG nodes"
  , "    for(const [k, g] of nodeEls.entries()){"
  , "      g.classList.toggle('node-changed', changedSet.has(k));"
  , "      g.classList.toggle('node-selected', selectedKey === k);"
  , "    }"
  , ""
  , "    // I/O box"
  , "    const ioBox = document.getElementById('io-box');"
  , "    ioBox.innerHTML = frame"
  , "      ? `<div class=\"io-card\"><h4>Input (Step ${currentStep})</h4><pre>${fmt(frame.input)}</pre></div><div class=\"io-card\"><h4>Output (Step ${currentStep})</h4><pre>${fmt(frame.output)}</pre></div>`"
  , "      : `<div class=\"io-card\"><h4>Base Snapshot</h4><pre>Step ${currentStep} (initial)</pre></div><div class=\"io-card\"><h4>Branch</h4><pre>${bc.br.name}</pre></div>`;"
  , ""
  , "    // Component list"
  , "    const listEl = document.getElementById('comp-list');"
  , "    listEl.innerHTML = '';"
  , "    const keys = Object.keys(snap).sort();"
  , "    for(const k of keys){"
  , "      const div = document.createElement('div');"
  , "      const diverged = cmpSnap && !eqVal(snap[k], cmpSnap[k]);"
  , "      div.className = 'comp-item' + (changedSet.has(k) ? ' changed' : '') + (selectedKey === k ? ' selected' : '') + (diverged ? ' diverged' : '');"
  , "      div.innerHTML = `<strong>${k}</strong><span class=\"comp-val\">${fmtInline(snap[k])}</span>`;"
  , "      div.addEventListener('click', () => { selectedKey = k; renderState(); });"
  , "      listEl.appendChild(div);"
  , "    }"
  , ""
  , "    // Detailed inspector"
  , "    const det = document.getElementById('detail-box');"
  , "    if(!selectedKey || !(selectedKey in snap)){"
  , "      det.innerHTML = '<span style=\"color:var(--muted)\">Click a stateful component node to inspect its JSON state and diff.</span>';"
  , "      return;"
  , "    }"
  , "    let html = `<div><strong>Component:</strong> <code>${selectedKey}</code></div>`;"
  , "    const chg = frame && frame.delta && frame.delta.changed && frame.delta.changed[selectedKey];"
  , "    if(chg){"
  , "      html += `<div class=\"diff-row\"><div class=\"diff-before\"><strong>Before</strong><pre>${fmt(chg.before)}</pre></div><div class=\"diff-after\"><strong>After</strong><pre>${fmt(chg.after)}</pre></div></div>`;"
  , "    } else {"
  , "      html += `<div style=\"margin-top:8px\"><pre>${fmt(snap[selectedKey])}</pre></div>`;"
  , "    }"
  , "    if(cmpSnap && selectedKey in cmpSnap){"
  , "      const same = eqVal(snap[selectedKey], cmpSnap[selectedKey]);"
  , "      html += `<div style=\"margin-top:10px;padding-top:8px;border-top:1px solid var(--border)\"><strong>Compare (${cmpBc.br.name} @ Step ${currentStep}):</strong> ${same ? '<span style=\"color:var(--ok)\">identical</span>' : '<span style=\"color:#fb7185\">DIVERGED</span>'}<pre style=\"margin-top:4px\">${fmt(cmpSnap[selectedKey])}</pre></div>`;"
  , "    }"
  , "    det.innerHTML = html;"
  , "  }"
  , ""
  , "  function stepBy(delta){"
  , "    const bc = branchCache[activeBranchIdx]; if(!bc) return;"
  , "    currentStep = Math.max(bc.minStep, Math.min(bc.maxStep, currentStep + delta));"
  , "    renderState();"
  , "  }"
  , "  function togglePlay(){"
  , "    const btn = document.getElementById('btn-play');"
  , "    if(playTimer){ clearInterval(playTimer); playTimer = null; btn.textContent = 'Play'; return; }"
  , "    btn.textContent = 'Pause';"
  , "    playTimer = setInterval(() => {"
  , "      const bc = branchCache[activeBranchIdx];"
  , "      if(!bc || currentStep >= bc.maxStep){ togglePlay(); return; }"
  , "      stepBy(1);"
  , "    }, 650);"
  , "  }"
  , ""
  , "  brSel.addEventListener('change', () => { activeBranchIdx = Number(brSel.value); syncSliderBounds(); renderState(); });"
  , "  cmpSel.addEventListener('change', () => { compareBranchIdx = Number(cmpSel.value); renderState(); });"
  , "  slider.addEventListener('input', () => { currentStep = Number(slider.value); renderState(); });"
  , "  document.getElementById('btn-prev').addEventListener('click', () => stepBy(-1));"
  , "  document.getElementById('btn-next').addEventListener('click', () => stepBy(1));"
  , "  document.getElementById('btn-play').addEventListener('click', togglePlay);"
  , "  document.addEventListener('keydown', e => {"
  , "    if(e.key === 'ArrowLeft') stepBy(-1);"
  , "    else if(e.key === 'ArrowRight') stepBy(1);"
  , "    else if(e.key === ' '){ e.preventDefault(); togglePlay(); }"
  , "  });"
  , ""
  , "  syncSliderBounds();"
  , "  renderState();"
  , "})();"
  ]
