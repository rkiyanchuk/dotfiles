// Claude Code Workflow-tool runtime for omp's eval JS kernel.
//
// A Claude Code workflow script is a module body that the runtime wraps in an
// async function and feeds these globals: agent, parallel, pipeline, phase, log,
// args, budget, workflow (see code-improver's tests/workflow-harness.js). This
// file supplies them on top of omp's eval `agent()` so improve.js runs unmodified.
//
// Usage inside an omp eval (language "js"):
//   const { runWorkflow } = await import("<skill dir>/workflow-runtime.js")
//   const result = await runWorkflow({ script, args, ompAgent: agent, ompLog: log, ompPhase: phase })

import { readFileSync, existsSync } from 'node:fs'
import { dirname, join } from 'node:path'

// Claude Code agent types -> omp agents. Plugin agents defined as markdown
// (frontmatter + system prompt) are run as omp `task` with that prompt prepended.
const OMP_AGENTS = new Set(['task', 'reviewer', 'scout', 'security-reviewer', 'sonic'])

const stripFrontmatter = (md) => md.replace(/^---\n[\s\S]*?\n---\n/, '')

// Resolve `plugin:name` against plugin roots whose .claude-plugin/plugin.json
// declares that plugin name.
function pluginAgentPrompt(agentType, pluginRoots) {
  const [plugin, name] = agentType.split(':')
  if (!name) return null
  for (const root of pluginRoots) {
    const manifest = join(root, '.claude-plugin', 'plugin.json')
    if (!existsSync(manifest) || JSON.parse(readFileSync(manifest, 'utf8')).name !== plugin) continue
    const md = join(root, 'agents', `${name}.md`)
    if (existsSync(md)) return stripFrontmatter(readFileSync(md, 'utf8'))
  }
  return null
}
// Skill-kind reviewers: Claude Code exposes plugin skills as `plugin:skill`.
// omp children load skills as skill://<name>; map the namespaced name to that.
const skillRewrite = (prompt) =>
  prompt.replace(/`?\b([a-z0-9-]+):([a-z0-9-]+)`?\s+skill/gi, 'skill://$2 skill (read it first)')

export async function runWorkflow({ script, args, ompAgent, ompLog, ompPhase, agentMap = {}, pluginRoots = [] }) {
  const roots = [dirname(dirname(script)), ...pluginRoots]
  let spent = 0

  const agent = async (prompt, opts = {}) => {
    const type = opts.agentType
    let ompName = 'task'
    let fullPrompt = prompt
    if (type) {
      if (agentMap[type]) ompName = agentMap[type]
      else if (OMP_AGENTS.has(type)) ompName = type
      else {
        const sys = pluginAgentPrompt(type, roots)
        if (!sys) throw new Error(`agent({agentType}): agent type '${type}' not found. Available agents: ${[...OMP_AGENTS].join(', ')}`)
        fullPrompt = `${sys}\n\n---\n\n${prompt}`
      }
    } else {
      fullPrompt = skillRewrite(prompt)
    }
    const h = await ompAgent(fullPrompt, {
      agent: ompName,
      label: opts.label,
      ...(opts.schema ? { schema: opts.schema, schemaMode: 'strict' } : {}),
    })
    const out = await h.wait()
    spent += String(prompt).length + JSON.stringify(out ?? '').length
    if (opts.schema && typeof out === 'string') {
      try { return JSON.parse(out) } catch { return null }
    }
    return out ?? null
  }

  const parallel = async (thunks) =>
    Promise.all(thunks.map((t) => Promise.resolve().then(t).catch(() => null)))
  const pipeline = async () => { throw new Error('pipeline() is not supported by this runtime') }
  const workflow = async () => { throw new Error('nested workflow() is not supported by this runtime') }
  const budget = { total: null, spent: () => Math.round(spent / 4), remaining: () => Infinity }

  const body = readFileSync(script, 'utf8').replace(/^export const meta/m, 'const meta')
  const fn = new Function('agent', 'parallel', 'pipeline', 'phase', 'log', 'args', 'budget', 'workflow',
    `return (async () => {\n${body}\n})()`)
  return fn(agent, parallel, pipeline, ompPhase ?? (() => {}), ompLog ?? console.log, args, budget, workflow)
}
