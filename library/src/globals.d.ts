declare const ALIAS: string | null

type ElementPatchMode =
  | 'remove'
  | 'outer'
  | 'inner'
  | 'replace'
  | 'prepend'
  | 'append'
  | 'before'
  | 'after'

type ElementPatchNamespace = 'html' | 'svg' | 'mathml'

interface ElementPatchOptions {
  selector?: string
  mode?: ElementPatchMode
  namespaceName?: ElementPatchNamespace
  ignoreMorphAttribute?: string
  preserveAttrAttribute?: string
  propChangeEvent?: string
  preserveAttributes?: string[]
  morphOwnershipAttribute?: string
  bypassMorphOwnership?: boolean
}

interface Element {
  startViewTransition(callback: () => void | Promise<void>): ViewTransition
  patchElements(html: string, options?: ElementPatchOptions): Element[]
  morph(content: Node, options?: ElementPatchOptions): Element
}

interface Document {
  patchElements(html: string, options?: ElementPatchOptions): Element[]
}

interface ShadowRoot {
  morph(content: Node, options?: ElementPatchOptions): ShadowRoot
}
