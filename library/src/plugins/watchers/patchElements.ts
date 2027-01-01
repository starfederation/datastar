// Icon: material-symbols:cloud-download
// Slug: Patches elements into the DOM.
// Description: Patches elements into the DOM.

import { watcher } from '@engine'
import {
  DATASTAR_PROP_CHANGE_EVENT,
  DATASTAR_SCOPE_CHILDREN_EVENT,
  DOCUMENT,
} from '@engine/consts'
import { prepareScript } from '@engine/csp'
import type { WatcherArgsValue } from '@engine/types'
import { aliasify, isStringTrue } from '@utils/text'
import { supportsViewTransitions } from '@utils/view-transitions'

const PATCH_MODES = [
  'remove',
  'outer',
  'inner',
  'replace',
  'prepend',
  'append',
  'before',
  'after',
] as const
type PatchElementsMode = (typeof PATCH_MODES)[number]

const NAMESPACES = ['html', 'svg', 'mathml'] as const
type Namespace = (typeof NAMESPACES)[number]

const aliasedIgnoreMorph = aliasify('ignore-morph')
const aliasedPreserveAttr = aliasify('preserve-attr')
const morphOwnershipAttr = 'data-morph-ownership'
const preservedAttributes = ['data-scope-children', 'data-rocket-host']

const nativePatchOptions = (overrides: ElementPatchOptions = {}) => ({
  ignoreMorphAttribute: aliasedIgnoreMorph,
  preserveAttrAttribute: aliasedPreserveAttr,
  propChangeEvent: DATASTAR_PROP_CHANGE_EVENT,
  preserveAttributes: preservedAttributes,
  morphOwnershipAttribute: morphOwnershipAttr,
  ...overrides,
})

watcher({
  name: 'datastar-patch-elements',
  apply(ctx, args) {
    const selector = typeof args.selector === 'string' ? args.selector : ''
    const mode = typeof args.mode === 'string' ? args.mode : 'outer'
    const namespace =
      typeof args.namespace === 'string' ? args.namespace : 'html'
    const useViewTransition = isStringTrue(args.useViewTransition)
    const viewTransitionSelector =
      typeof args.viewTransitionSelector === 'string'
        ? args.viewTransitionSelector
        : ''
    const elements = args.elements

    if (!PATCH_MODES.includes(mode as PatchElementsMode)) {
      throw ctx.error('PatchElementsInvalidMode', { mode })
    }
    if (!selector && mode !== 'outer' && mode !== 'replace') {
      throw ctx.error('PatchElementsExpectedSelector')
    }
    if (!NAMESPACES.includes(namespace as Namespace)) {
      throw ctx.error('PatchElementsInvalidNamespace', { namespace })
    }

    const patch = () => onPatchElements(selector, mode as PatchElementsMode, namespace as Namespace, elements)

    if (useViewTransition) {
      let target: Document | Element = DOCUMENT
      if (viewTransitionSelector) {
        const el = DOCUMENT.querySelector(viewTransitionSelector)
        if (el) target = el
      }
      if (supportsViewTransitions(target)) {
        target.startViewTransition(() => patch())
        return
      }
    }
    patch()
  },
})

const onPatchElements = (
  selector: string,
  mode: PatchElementsMode,
  namespace: Namespace,
  elements: WatcherArgsValue,
) => {
  if (typeof elements !== 'string') return
  const patched = DOCUMENT.patchElements(
    elements,
    nativePatchOptions({
      selector,
      mode,
      namespaceName: namespace,
    }),
  )
  for (const element of patched) {
    execute(element)
    if (
      (mode === 'outer' || mode === 'inner') &&
      element.closest('[data-scope-children]')
    ) {
      element.closest('[data-scope-children]')!.dispatchEvent(
        new CustomEvent(DATASTAR_SCOPE_CHILDREN_EVENT, { bubbles: false }),
      )
    }
  }
}

const scripts = new WeakSet<HTMLScriptElement>()
for (const script of DOCUMENT.querySelectorAll('script')) {
  scripts.add(script)
}

const execute = (target: Element): void => {
  const elScripts =
    target instanceof HTMLScriptElement
      ? [target]
      : target.querySelectorAll('script')
  for (const old of elScripts) {
    if (scripts.has(old)) continue
    const script = DOCUMENT.createElement('script')
    for (const { name, value } of old.attributes) {
      script.setAttribute(name, value)
    }
    prepareScript(script, old.text)
    old.replaceWith(script)
    scripts.add(script)
  }
}

export const setMorphOwnership = (
  host: Element,
  ownership: boolean | 'children',
) => {
  if (ownership) {
    host.setAttribute(morphOwnershipAttr, String(ownership))
  } else {
    host.removeAttribute(morphOwnershipAttr)
  }
}

export const morph = (
  oldElt: Element | ShadowRoot,
  newContent: DocumentFragment | Element,
  mode: 'outer' | 'inner' = 'outer',
  ownContent = false,
): void => {
  oldElt.morph(
    newContent,
    nativePatchOptions({
      mode,
      bypassMorphOwnership: ownContent,
    }),
  )
}
