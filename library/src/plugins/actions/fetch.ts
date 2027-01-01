// Icon: mdi:arrow
// Slug: Sends fetch requests to the backend.
// Description: Sends requests through the native EventSource transport.

import { action } from '@engine'
import {
  DATASTAR_FETCH_EVENT,
  DOCUMENT,
  HTMLInput,
} from '@engine/consts'
import { prepareScript } from '@engine/csp'
import { filtered, startPeeking, stopPeeking } from '@engine/signals'
import type {
  DatastarFetchEvent,
  HTMLOrSVG,
  SignalFilterOptions,
  WatcherArgs,
} from '@engine/types'
import { kebab } from '@utils/text'

type RetryPolicy =
  | 'spec'
  | 'never'
  | 'on-network-error'
  | 'on-error'
  | 'always'

type NativeEventSourceInit = EventSourceInit & {
  method?: string
  headers?: Record<string, string>
  body?: BodyInit | null
  signal?: AbortSignal
  lastEventId?: string
  retry?: {
    policy?: RetryPolicy
    interval?: number
    scaler?: number
    maxWait?: number
    maxCount?: number
  }
  openWhenHidden?: boolean
  responseMode?: 'sse' | 'any'
  form?: HTMLFormElement
  submitter?: HTMLElement | null
  cancelKey?: string
  cancelOnDisconnect?: Element | null
}

type NativeResponseEvent = Event & {
  status: number
  statusText: string
  headers: Headers
  url: string
  ok: boolean
  body: ArrayBuffer
}

type NativeStateEvent = Event & {
  reason: string
  attempt: number
  delay: number
}

const methodSupportsRequestBody = (method: string): boolean =>
  !['GET', 'DELETE'].includes(method)
const decoder = new TextDecoder()

const createHttpMethod = (
  name: string,
  method: string,
  openWhenHiddenDefault: boolean = true,
): void =>
  action({
    name,
    apply: async (
      { el, evt, error },
      url: string,
      {
        selector,
        headers: userHeaders,
        contentType = 'json',
        filterSignals: { include = /.*/, exclude = /(^|\.)_/ } = {},
        openWhenHidden = openWhenHiddenDefault,
        payload,
        requestCancellation = 'auto',
        responseOverrides,
        retry = 'auto',
        retryInterval = 1_000,
        retryScaler = 2,
        retryMaxWait = 30_000,
        retryMaxCount = 10,
      }: FetchArgs = {},
    ) => {
      const cancelOnDisconnect = requestCancellation === 'cleanup'
      let cleanupFn = () => {}

      try {
        if (!url?.length) {
          throw error('FetchNoUrlProvided', { action })
        }

        dispatchFetch(STARTED, el, {})

        const headers: Record<string, any> = {
          Accept: 'text/event-stream, text/html, application/json',
          'Datastar-Request': true,
        }
        if (contentType === 'json' && methodSupportsRequestBody(method)) {
          headers['Content-Type'] = 'application/json'
        }
        Object.assign(headers, userHeaders)

        const urlInstance = new URL(url, DOCUMENT.baseURI)
        const queryParams = new URLSearchParams(urlInstance.search)
        let body: BodyInit | undefined
        let formEl: HTMLFormElement | null = null
        let submitter: HTMLElement | null = null

        if (contentType === 'json') {
          startPeeking()
          const requestPayload =
            payload !== undefined ? payload : filtered({ include, exclude })
          stopPeeking()
          const encoded = JSON.stringify(requestPayload)
          if (methodSupportsRequestBody(method)) {
            body = encoded
          } else {
            queryParams.set('datastar', encoded)
          }
        } else if (contentType === 'form') {
          formEl = (
            selector ? DOCUMENT.querySelector(selector) : el.closest('form')
          ) as HTMLFormElement | null
          if (!formEl) {
            throw error('FetchFormNotFound', { action, selector })
          }

          if (!formEl.noValidate && !formEl.checkValidity()) {
            formEl.reportValidity()
            return
          }

          let candidate = el as HTMLElement | null
          if (el === formEl && evt instanceof SubmitEvent) {
            candidate = evt.submitter
          } else if (el !== formEl) {
            const preventDefault = (evt: Event) => evt.preventDefault()
            formEl.addEventListener('submit', preventDefault)
            cleanupFn = () => {
              formEl!.removeEventListener('submit', preventDefault)
            }
          }
          if (
            candidate instanceof HTMLButtonElement ||
            (candidate instanceof HTMLInput && candidate.type === 'submit')
          ) {
            submitter = candidate
          }
        } else {
          throw error('FetchInvalidContentType', { action, contentType })
        }

        urlInstance.search = queryParams.toString()
        const requestUrl = urlInstance.toString()

        const retryPolicy: RetryPolicy =
          retry === 'auto'
            ? 'on-network-error'
            : retry === 'error'
              ? 'on-error'
              : retry === 'always'
                ? 'always'
                : 'never'

        const options: NativeEventSourceInit = {
          method,
          headers,
          body,
          retry: {
            policy: retryPolicy,
            interval: retryInterval,
            scaler: retryScaler,
            maxWait: retryMaxWait,
            maxCount: retryMaxCount,
          },
          openWhenHidden,
          responseMode: 'any',
          cancelKey:
            requestCancellation === 'auto' || cancelOnDisconnect
              ? `${method} ${url}`
              : '',
          cancelOnDisconnect: cancelOnDisconnect ? el : null,
          signal:
            requestCancellation instanceof AbortController
              ? requestCancellation.signal
              : undefined,
        }
        if (formEl) {
          options.form = formEl
          options.submitter = submitter
        }

        const source = new EventSource(
          requestUrl,
          options as NativeEventSourceInit as EventSourceInit,
        )

        await new Promise<void>((resolve) => {
          let settled = false
          const finish = () => {
            if (settled) return
            settled = true
            resolve()
          }

          const dispatchNonSSE = (
            dispatchType: string,
            response: NativeResponseEvent,
            name: string,
            overrides?: ResponseOverrides,
            ...argNames: string[]
          ) => {
            const argsRaw: WatcherArgs = {
              [name]: decoder.decode(response.body),
            }
            for (const n of argNames) {
              let v = response.headers.get(`datastar-${kebab(n)}`)
              if (overrides) {
                const o = (overrides as any)[n]
                if (o) v = typeof o === 'string' ? o : JSON.stringify(o)
              }
              if (v) argsRaw[n] = v
            }
            dispatchFetch(dispatchType, el, argsRaw)
          }

          source.addEventListener('response', (evt) => {
            const response = evt as unknown as NativeResponseEvent
            const status = response.status
            if (status >= 400) {
              dispatchFetch(ERROR, el, { status: status.toString() })
              return
            }
            if (!response.ok) return

            const ct = response.headers.get('Content-Type')
            if (ct?.includes('text/html')) {
              dispatchNonSSE(
                'datastar-patch-elements',
                response,
                'elements',
                responseOverrides,
                'selector',
                'mode',
                'namespace',
                'useViewTransition',
                'viewTransitionSelector',
              )
              return
            }
            if (ct?.includes('application/json')) {
              dispatchNonSSE(
                'datastar-patch-signals',
                response,
                'signals',
                responseOverrides,
                'onlyIfMissing',
              )
              return
            }
            if (ct?.includes('text/javascript')) {
              const script = DOCUMENT.createElement('script')
              const attributes = response.headers.get(
                'datastar-script-attributes',
              )
              if (attributes) {
                for (const [name, value] of Object.entries(
                  JSON.parse(attributes),
                )) {
                  script.setAttribute(name, value as string)
                }
              }
              prepareScript(script, decoder.decode(response.body))
              DOCUMENT.head.appendChild(script)
            }
          })

          const onSSEEvent = (evt: Event) => {
            const data = (evt as MessageEvent).data
            if (typeof data !== 'string') return
            const argsRawLines: Record<string, string[]> = {}
            for (const line of data.split('\n')) {
              const i = line.indexOf(' ')
              const k = line.slice(0, i)
              const v = line.slice(i + 1)
              ;(argsRawLines[k] ||= []).push(v)
            }
            const argsRaw = Object.fromEntries(
              Object.entries(argsRawLines).map(([k, v]) => [k, v.join('\n')]),
            )
            if (!cancelOnDisconnect || el.isConnected) {
              dispatchFetch(evt.type, el, argsRaw)
            }
          }

          source.addEventListener('datastar-patch-elements', onSSEEvent)
          source.addEventListener('datastar-patch-signals', onSSEEvent)

          source.addEventListener('retry', () => {
            dispatchFetch(RETRYING, el, {})
          })

          source.addEventListener('close', (evt) => {
            if (settled) return
            if ((evt as unknown as NativeStateEvent).reason === 'retries-exhausted') {
              dispatchFetch(RETRIES_FAILED, el, {})
            }
            finish()
          })
        })
      } catch (err: any) {
        throw error('FetchFailed', {
          method,
          url,
          error: err?.message ?? String(err),
        })
      } finally {
        dispatchFetch(FINISHED, el, {})
        cleanupFn()
      }
    },
  })

createHttpMethod('get', 'GET', false)
createHttpMethod('patch', 'PATCH')
createHttpMethod('post', 'POST')
createHttpMethod('put', 'PUT')
createHttpMethod('query', 'QUERY')
createHttpMethod('delete', 'DELETE')

export const STARTED = 'started'
export const FINISHED = 'finished'
export const ERROR = 'error'
export const RETRYING = 'retrying'
export const RETRIES_FAILED = 'retries-failed'

const dispatchFetch = (type: string, el: HTMLOrSVG, argsRaw: WatcherArgs) =>
  DOCUMENT.dispatchEvent(
    new CustomEvent<DatastarFetchEvent>(DATASTAR_FETCH_EVENT, {
      detail: { type, el, argsRaw },
    }),
  )

type ResponseOverrides =
  | {
      selector?: string
      mode?: string
      namespace?: string
      useViewTransition?: boolean
      viewTransitionSelector?: string
    }
  | {
      onlyIfMissing?: boolean
    }

export type FetchArgs = {
  selector?: string
  headers?: Record<string, string>
  contentType?: 'json' | 'form'
  filterSignals?: SignalFilterOptions
  openWhenHidden?: boolean
  payload?: any
  requestCancellation?: 'auto' | 'cleanup' | 'disabled' | AbortController
  responseOverrides?: ResponseOverrides
  retry?: 'auto' | 'error' | 'always' | 'never'
  retryInterval?: number
  retryScaler?: number
  retryMaxWait?: number
  retryMaxCount?: number
}
