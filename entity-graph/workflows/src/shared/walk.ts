// Walks down the tree, with egdb's own walk (egdb-client's `computeWindow`), over what is already in memory: the
// engine's store, or what the window has read. The app writes no walk of its own: egdb's cuts a loop only along the
// path that makes it (an item in two places shows in both), and follows links out of any type (`*`).

import { computeWindow, groupKey, WILDCARD, type CachedLink, type EntityView, type Filter, type TreeRow, type Values } from 'egdb-client'

/** What a walk reads: an item's values (its type among them), and the items each link type leads to from it, in order. */
export interface Graph {
  values(id: string): Values | undefined
  out(id: string, linkType: string): readonly string[]
}

export interface WalkOptions {
  /** The link types followed out of every item. */
  follow: readonly string[]
  /** The walk goes below an item only when this matches it (the root too). */
  descend?: Filter
  /** An item is a row only when this matches it. */
  include?: Filter
  /** With `include`: an item it refuses still shows when something below it matches (`TreeRow.matched` is false). */
  includeAncestors?: boolean
  /** Paths (root first) the walk does not go below. */
  collapsed?: readonly (readonly string[])[]
  /** At most this many rows. */
  limit?: number
}

/** The graph as egdb's cache would hold it: values, and the followed link groups, outbound. */
function viewOf(graph: Graph, follow: readonly string[]): EntityView {
  return {
    get: (id) => {
      const values = graph.values(id)
      if (!values) return undefined
      const links: Record<string, CachedLink[]> = {}
      for (const t of follow)
        links[groupKey(t, 'outbound')] = graph.out(id, t).map((d, i) => ({ source: id, destination: d, link_type: t, sort: i, event: null }))
      return { id, values, links }
    },
  }
}

/** The rows under `root`, depth first, the root first (depth 0). */
export function walk(graph: Graph, root: string, opts: WalkOptions): TreeRow[] {
  const limit = opts.limit ?? 100_000
  return computeWindow(viewOf(graph, opts.follow), {
    root: [root],
    query: {
      follow: { [WILDCARD]: opts.follow.map((t) => [t, 'outbound', null] as const) },
      descend: opts.descend,
      include: opts.include,
      includeAncestors: opts.includeAncestors,
      collapsed: opts.collapsed,
    },
    offset: 0,
    limit,
    lookahead: 0,
    maxSteps: 1_000_000,
  }).rows
}
