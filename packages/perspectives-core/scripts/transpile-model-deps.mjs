#!/usr/bin/env node
import fs from 'node:fs/promises'
import path from 'node:path'
import url from 'node:url'
import https from 'node:https'

const __dirname = path.dirname(url.fileURLToPath(import.meta.url))
const root = path.resolve(__dirname, '..')
// The source lives alongside the generated module in src/core under a distinct module name.
const defaultInFile = path.join(root, 'src/core/modelDependencies_source.purs')
let outFile = path.join(root, 'src/core/modelDependencies.purs')

// CLI args (support both --flag=value and --flag value)
const argv = process.argv.slice(2)
function parseArgs(argv) {
  const out = { dryRun: false, cacheDir: null, inFile: null, outFile: null, refresh: false }
  for (let i = 0; i < argv.length; i++) {
    const a = argv[i]
    if (a === '--dry-run') { out.dryRun = true; continue }
    if (a === '--refresh') { out.refresh = true; continue }
    if (a === '--cache-dir') { out.cacheDir = argv[i + 1]; i++; continue }
    if (a === '--in-file') { out.inFile = argv[i + 1]; i++; continue }
    if (a === '--out-file') { out.outFile = argv[i + 1]; i++; continue }
    if (a.startsWith('--cache-dir=')) { out.cacheDir = a.split('=')[1]; continue }
    if (a.startsWith('--in-file=')) { out.inFile = a.split('=')[1]; continue }
    if (a.startsWith('--out-file=')) { out.outFile = a.split('=')[1]; continue }
  }
  return out
}
const parsed = parseArgs(argv)
const dryRun = parsed.dryRun
const srcFile = parsed.inFile ? path.resolve(parsed.inFile) : defaultInFile
if (parsed.outFile) outFile = path.resolve(parsed.outFile)
const cacheDir = parsed.cacheDir ? path.resolve(parsed.cacheDir) : path.join(root, '.cache', 'sidecars')
const refresh = parsed.refresh || process.env.PDR_REFRESH_SIDECARS === '1' || process.env.PDR_REFRESH_SIDECARS === 'true'

// Config: versions per stable model uri (optional, can be omitted for now)
const configPath = path.join(__dirname, 'transpile.config.json')
let config = { models: {} }
try {
  const raw = await fs.readFile(configPath, 'utf8')
  config = JSON.parse(raw)
} catch {
  // optional
}

// Regexes (translated from identifiers.purs)
const typePattern = /^(model:\/\/[^/]+#[^$]+)\$?(.*)$/
const localNameRegex = /^model:\/\/[^/]+#[^#$\/]+\$([^$\/]+)$/

// Local helpers re-implementing small parts used by transitionaryTypeSwitching
const splitTypeUri = (s) => {
  const m = s.match(typePattern)
  if (!m) return null
  const modelUri = m[1]
  const localName = m[2] ?? ''
  return { modelUri, localName }
}

const newModelPattern = /^model:\/\/([^/]+)#([^$\/]+)$/
const modelUri2ModelUrl = (s) => {
  const m = s.match(newModelPattern)
  if (!m) throw new Error(`modelUri2ModelUrl: not a model uri: ${s}`)
  const authority = m[1]
  const localModelName = m[2]
  const parts = authority.split('.')
  if (parts.length < 2) throw new Error('authority needs at least two parts')
  const toplevel = parts[parts.length - 1]
  const secondLevel = parts[parts.length - 2]
  const ns = parts.join('_')
  return {
    repositoryUrl: `https://${secondLevel}.${toplevel}/models_${ns}`,
    documentName: `${ns}-${localModelName}.json`
  }
}

// Fetch from the remote source of truth first; cache is only a fallback when network fetch fails.
async function fetchWithCache(urlStr, cachePath, { refresh = false } = {}) {
  await fs.mkdir(path.dirname(cachePath), { recursive: true })
  const u = new URL(urlStr)
  if (refresh) {
    u.searchParams.set('_ts', Date.now().toString())
  }
  try {
    const data = await new Promise((resolve, reject) => {
      const options = {
        headers: refresh ? { 'Cache-Control': 'no-cache', 'Pragma': 'no-cache' } : undefined
      }
      https.get(u, options, (res) => {
        if (res.statusCode !== 200) {
          reject(new Error(`HTTP ${res.statusCode} for ${u.toString()}`))
          res.resume()
          return
        }
        let chunks = ''
        res.setEncoding('utf8')
        res.on('data', (d) => (chunks += d))
        res.on('end', () => resolve(chunks))
      }).on('error', reject)
    })
    await fs.writeFile(cachePath, data, 'utf8')
    return data
  } catch (remoteErr) {
    // For missing resources we should not silently use an old local copy.
    if (remoteErr && typeof remoteErr.message === 'string' && remoteErr.message.startsWith('HTTP 404')) {
      throw remoteErr
    }
    try {
      const cached = await fs.readFile(cachePath, 'utf8')
      console.warn(`[transpile] Falling back to cached sidecar for ${path.basename(cachePath)}: ${remoteErr.message}`)
      return cached
    } catch {
      throw remoteErr
    }
  }
}

function parseVersionFromDocName(documentName) {
  const m = documentName.match(/@([0-9]+(?:\.[0-9]+)*)\.json$/)
  return m ? m[1] : null
}

function compareVersionStrings(a, b) {
  const as = a.split('.').map((x) => Number.parseInt(x, 10) || 0)
  const bs = b.split('.').map((x) => Number.parseInt(x, 10) || 0)
  const len = Math.max(as.length, bs.length)
  for (let i = 0; i < len; i++) {
    const ai = as[i] ?? 0
    const bi = bs[i] ?? 0
    if (ai > bi) return 1
    if (ai < bi) return -1
  }
  return 0
}

async function findLatestDocumentName(stableModelUri) {
  const m = stableModelUri.match(newModelPattern)
  if (!m) throw new Error(`Cannot resolve latest document for non-model uri: ${stableModelUri}`)
  const authority = m[1]
  const localModelName = m[2]
  const ns = authority.split('.').join('_')
  const { repositoryUrl } = modelUri2ModelUrl(stableModelUri)
  const prefix = `${ns}-${localModelName}@`
  const allDocsUrl = `${repositoryUrl}/_all_docs?startkey=${encodeURIComponent(JSON.stringify(prefix))}&endkey=${encodeURIComponent(JSON.stringify(prefix + '\\ufff0'))}&include_docs=false`
  const allDocsCache = path.join(cacheDir, `${ns}-${localModelName}-all_docs.json`)
  const payload = JSON.parse(await fetchWithCache(allDocsUrl, allDocsCache, { refresh }))
  const rows = Array.isArray(payload.rows) ? payload.rows : []
  const candidateNames = rows
    .map((r) => r && r.id)
    .filter((id) => typeof id === 'string' && id.startsWith(prefix) && id.endsWith('.json'))
  if (candidateNames.length === 0) {
    throw new Error(`No versioned document found for ${stableModelUri}`)
  }
  candidateNames.sort((x, y) => {
    const xv = parseVersionFromDocName(x) || '0'
    const yv = parseVersionFromDocName(y) || '0'
    return compareVersionStrings(xv, yv)
  })
  return candidateNames[candidateNames.length - 1]
}

// Build stable id for a readable FQN using a StableIdMapping JSON
function idUriForContext(m, ctxFqn) {
  const ns = typeUri2typeNameSpace_(ctxFqn)
  // Root context base-case: only if mapping recognizes this FQN as a context
  if (ns === ctxFqn) {
    const cuid = lookupContextCuid(m, ctxFqn)
    return cuid ? m.modelIdentifier : null
  }
  const nsTid = idUriForContext(m, ns)
  const cuid = lookupContextCuid(m, ctxFqn)
  return nsTid && cuid ? `${nsTid}$${cuid}` : null
}
function idUriForRole(m, roleFqn) {
  if (!roleFqn.includes('$')) return null
  const cuid = lookup(m.roleCuids, m.roles, roleFqn)
  if (!cuid) return null
  const ctxFqn = typeUri2typeNameSpace_(roleFqn)
  const ctxTid = idUriForContext(m, ctxFqn)
  return ctxTid && cuid ? `${ctxTid}$${cuid}` : null
}
function idUriForProperty(m, propFqn) {
  const cuid = lookup(m.propertyCuids, m.properties, propFqn)
  if (!cuid) return null
  const roleFqn = typeUri2typeNameSpace_(propFqn)
  const roleTid = idUriForRole(m, roleFqn)
  return roleTid && cuid ? `${roleTid}$${cuid}` : null
}
function idUriForView(m, viewFqn) {
  const cuid = lookup(m.viewCuids, m.views, viewFqn)
  if (!cuid) return null
  const roleFqn = typeUri2typeNameSpace_(viewFqn)
  const roleTid = idUriForRole(m, roleFqn)
  return roleTid && cuid ? `${roleTid}$${cuid}` : null
}
function idUriForState(m, stateFqn) {
  if (!stateFqn.includes('$')) return null
  const nsFqn = typeUri2typeNameSpace_(stateFqn)
  // If parent is a role, attach to role TID
  const parentRoleCuid = lookup(m.roleCuids, m.roles, nsFqn)
  if (parentRoleCuid) {
    const parentTid = idUriForRole(m, nsFqn)
    const stTid = lookup(m.stateCuids, m.states, stateFqn)
    return parentTid && stTid ? `${parentTid}$${stTid}` : null
  }
  // If parent is a context, attach to context TID
  const parentCtxCuid = lookupContextCuid(m, nsFqn)
  if (parentCtxCuid) {
    const parentTid = idUriForContext(m, nsFqn)
    const stTid = lookup(m.stateCuids, m.states, stateFqn)
    return parentTid && stTid ? `${parentTid}$${stTid}` : null
  }
  // Otherwise nested under another state
  const stTid = lookup(m.stateCuids, m.states, stateFqn)
  if (!stTid) return null
  if (nsFqn === stateFqn) return null
  const parent = idUriForState(m, nsFqn)
  return parent ? `${parent}$${stTid}` : null
}
function idUriForAction(m, actionFqn) {
  // Only proceed if this FQN is recognized as an action
  const actTid = lookup(m.actionCuids, m.actions, actionFqn)
  if (!actTid) return null
  const stateFqn = typeUri2typeNameSpace_(actionFqn)
  const stateTid = idUriForState(m, stateFqn)
  return stateTid && actTid ? `${stateTid}$${actTid}` : null
}
function typeUri2typeNameSpace_(s) {
  const idx = s.lastIndexOf('$')
  return idx === -1 ? s : s.slice(0, idx)
}
function typeUri2LocalName(s) {
  const idx = s.lastIndexOf('$')
  return idx === -1 ? null : s.slice(idx + 1)
}
function lookup(cuids, aliases, fqn) {
  if (cuids && cuids[fqn]) return cuids[fqn]
  if (aliases && aliases[fqn] && cuids[aliases[fqn]]) return cuids[aliases[fqn]]
  return null
}
// Context lookup is similar to generic lookup but also treats the model root as present
// when a modelIdentifier exists. This mirrors that the root context resolves to the
// modelIdentifier without needing a specific context cuid.
function lookupContextCuid(m, fqn) {
  if (m && m.contextCuids && m.contextCuids[fqn]) return m.contextCuids[fqn]
  if (m && m.contexts && m.contextCuids) {
    const canonical = m.contexts[fqn]
    if (canonical && m.contextCuids[canonical]) return m.contextCuids[canonical]
  }
  return null
}
function escapeRegex(s) {
  return s.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')
}

// Individuals: modelUri + single $local segment; lookup by last segment in contextIndividuals/roleIndividuals
function hasSingleLocalSegment(s) {
  const count = (s.match(/\$/g) || []).length
  return count === 1
}

// Main
;(async () => {
  // Map readable model URIs to stable ones (fallback to given URI if unmapped)
  // NOTE: extend this map as needed.
  const readableToStable = 
    {
      "model://perspectives.domains#System": "model://perspectives.domains#tiodn6tcyc",
      "model://perspectives.domains#CouchdbManagement": "model://perspectives.domains#xyfxpg3lzq",
      "model://perspectives.domains#BodiesWithAccounts": "model://perspectives.domains#bxxptg50jp",
      "model://perspectives.domains#SharedFileServices": "model://perspectives.domains#xjrfkxrzyt",
      "model://perspectives.domains#BrokerServices": "model://perspectives.domains#zjuzxbqpgc",
      "model://perspectives.domains#HyperContext": "model://perspectives.domains#hkfgpmwt93",
      "model://perspectives.domains#Utilities": "model://perspectives.domains#l75w588kuk",
      "model://perspectives.domains#Couchdb": "model://perspectives.domains#nip6odtx4r",
      "model://perspectives.domains#Serialise": "model://perspectives.domains#dcm0arlqnz",
      "model://perspectives.domains#Sensor": "model://perspectives.domains#s2gyoyohau",
      "model://perspectives.domains#Parsing": "model://perspectives.domains#salp36dvb9",
      "model://perspectives.domains#Files": "model://perspectives.domains#piln392sut",
      "model://perspectives.domains#RabbitMQ": "model://perspectives.domains#m203lt2idk",
      "model://perspectives.domains#HelpProject": "model://perspectives.domains#siqjgdxh28"
    };
    
  const text = await fs.readFile(srcFile, 'utf8')

  // Find all string literals containing model:// URIs
  // COPILOT_SENTINEL: escaped-URI test
  // Also match escaped occurrences inside JSON strings, e.g. \"model://...\"
  const stringLitRe = /"model:\/\/[^"\\]+"/g
  const escapedLitRe = /\\"model:\/\/[^"\\]+\\"/g
  const matches = [
    ...[...text.matchAll(stringLitRe)].map(m => ({ match: m[0], index: m.index })),
    ...[...text.matchAll(escapedLitRe)].map(m => ({ match: m[0], index: m.index }))
  ]

  // Deduplicate by string value
  const unique = new Map()
  for (const m of matches) unique.set(m.match, m)

  const replacements = new Map()
  // Cache sidecar mappings per (stable) model uri and version key
  const mappingCache = new Map()
  async function getMapping(modelUri) {
    const stableModelUri = readableToStable[modelUri] || modelUri
    const version = (config.models?.[stableModelUri]) ?? (config.models?.[modelUri])
    const key = version ? `${stableModelUri}@${version}` : stableModelUri
    if (mappingCache.has(key)) return mappingCache.get(key)
    const { repositoryUrl, documentName } = modelUri2ModelUrl(key)
    let mapping
    try {
      const attachmentUrl = `${repositoryUrl}/${documentName}/stableIdMapping.json`
      const attachmentCache = path.join(cacheDir, `${documentName}-stableIdMapping.json`)
      mapping = JSON.parse(await fetchWithCache(attachmentUrl, attachmentCache, { refresh }))
    } catch (e) {
      const latestDocName = await findLatestDocumentName(stableModelUri)
      if (version) {
        console.warn(`[transpile] Version ${version} for ${stableModelUri} unavailable; using latest ${latestDocName}.`)
      }
      const att2 = `${repositoryUrl}/${latestDocName}/stableIdMapping.json`
      const cache2 = path.join(cacheDir, `${latestDocName}-stableIdMapping.json`)
      mapping = JSON.parse(await fetchWithCache(att2, cache2, { refresh }))
    }
    mappingCache.set(key, mapping)
    return mapping
  }

  function computeStable(mapping, fqn) {
    let stable = null
    // Individuals first (by local name or full FQN)
    if (hasSingleLocalSegment(fqn)) {
      const local = typeUri2LocalName(fqn)
      if (local) {
        if (mapping.contextIndividuals && (mapping.contextIndividuals[local] || mapping.contextIndividuals[fqn])) {
          stable = mapping.contextIndividuals[local] || mapping.contextIndividuals[fqn]
        } else if (mapping.roleIndividuals && (mapping.roleIndividuals[local] || mapping.roleIndividuals[fqn])) {
          stable = mapping.roleIndividuals[local] || mapping.roleIndividuals[fqn]
        }
      }
    }
    const isAction = !!lookup(mapping.actionCuids, mapping.actions, fqn)
    const isProperty = !!lookup(mapping.propertyCuids, mapping.properties, fqn)
    const isView = !!lookup(mapping.viewCuids, mapping.views, fqn)
    const isState = !!lookup(mapping.stateCuids, mapping.states, fqn)
    const isRole = !!lookup(mapping.roleCuids, mapping.roles, fqn)
    const isContext = !!lookupContextCuid(mapping, fqn)
    if (!stable && isAction) stable = idUriForAction(mapping, fqn)
    if (!stable && isProperty) stable = idUriForProperty(mapping, fqn)
    if (!stable && isView) stable = idUriForView(mapping, fqn)
    if (!stable && isRole) stable = idUriForRole(mapping, fqn)
    if (!stable && isContext) stable = idUriForContext(mapping, fqn)
    if (!stable && isState) stable = idUriForState(mapping, fqn)
    // Fallback: bare model URI mapping
    if (!stable && !fqn.includes('$') && readableToStable[fqn]) {
      stable = readableToStable[fqn]
    }
    if (stable && /@/.test(stable)) stable = stable.replace(/@[^$]+/, '')
    return stable
  }

  for (const [str] of unique) {
    const isEscaped = str.startsWith('\\"')
    const raw = isEscaped ? str.slice(2, -2) : str.slice(1, -1)
    // Inner scan: split glued sequences and replace each model:// occurrence
    const innerRe = /model:\/\/.*?(?=(?:model:\/\/)|["\\]|$)/g
    const parts = [...raw.matchAll(innerRe)]
    if (parts.length === 0) continue
    let cursor = 0
    let outStr = ''
    let changed = false
    for (const m of parts) {
      const uri = m[0]
      const start = m.index
      const end = start + uri.length
      outStr += raw.slice(cursor, start)
      try {
        const sp = splitTypeUri(uri)
        if (!sp) {
          outStr += uri
        } else {
          const mapping = await getMapping(sp.modelUri)
          const stable = computeStable(mapping, uri)
          if (stable) {
            outStr += stable
            changed = true
          } else {
            console.warn(`[transpile] No mapping found for ${uri}`)
            outStr += uri
          }
        }
      } catch (e) {
        console.warn(`[transpile] Failed inner mapping for ${uri}: ${e.message}`)
        outStr += uri
      }
      cursor = end
    }
    outStr += raw.slice(cursor)
    if (!changed) continue
    const replaced = isEscaped ? `\\"${outStr}\\"` : `"${outStr}"`
    replacements.set(str, replaced)
  }

  if (replacements.size === 0) {
    console.log('[transpile] No changes needed.')
    process.exit(0)
  }

  // Apply replacements conservatively
  let out = text
  for (const [from, to] of replacements) {
    const re = new RegExp(escapeRegex(from), 'g')
    out = out.replace(re, to)
  }
  out = out.replace(
    /^module Perspectives\.ModelDependenciesSource where$/m,
    'module Perspectives.ModelDependencies where'
  )

  if (dryRun) {
    console.log(`[transpile] Would replace ${replacements.size} string(s). Use without --dry-run to apply.`)
    process.exit(0)
  }

  await fs.writeFile(outFile, out, 'utf8')
  console.log(`[transpile] Wrote ${replacements.size} replacement(s) to ${path.relative(root, outFile)} from ${path.relative(root, srcFile)}`) 
})().catch((e) => {
  console.error('[transpile] Error:', e)
  process.exit(1)
})
