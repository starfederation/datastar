// Icon: mdi:arrow
// Slug: Sends fetch requests to the backend.
// Description: Sends requests to the backend through the native EventSource
// transport and handles the responses.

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
}

type EventSourceResponseEvent = Event & {
  response: Response
}

// Map of abort controllers keyed by method and URL
const abortControllers = new Map<string, Map<string, AbortController>>()
const methodSupportsRequestBody = (method: string): boolean =>
  !['GET', 'DELETE'].includes(method)

const createHttpMethod = (
  name: string,
  method: string,
  openWhenHiddenDefault: boolean = true,
): void =>
  action({
    name,
    apply: async (
      { el, evt, error, cleanups },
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
      const controller =
        requestCancellation instanceof AbortController
          ? requestCancellation
          : new AbortController()
      const cleanupName = `@${name}`
      const cancelOnDisconnect = requestCancellation === 'cleanup'
      let requestCleanup: (() => void) | undefined
      if (requestCancellation === 'auto' || cancelOnDisconnect) {
        const controllers = abortControllers.get(method) ?? new Map()
        controllers.get(url)?.abort()
        controllers.set(url, controller)
        abortControllers.set(method, controllers)
      }
      if (cancelOnDisconnect) {
        cleanups.get(cleanupName)?.()
        requestCleanup = async () => {
          controller.abort()
          await Promise.resolve()
        }
        cleanups.set(cleanupName, requestCleanup)
      }

      let cleanupFn = () => {}

      try {
        if (!url?.length) {
          throw error('FetchNoUrlProvided', { action })
        }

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
          const formEl = (
            selector ? DOCUMENT.querySelector(selector) : el.closest('form')
          ) as HTMLFormElement
          if (!formEl) {
            throw error('FetchFormNotFound', { action, selector })
          }

          if (!formEl.noValidate && !formEl.checkValidity()) {
            formEl.reportValidity()
            return
          }

          const formData = new FormData(formEl)
          let submitter = el as HTMLElement | null

          if (el === formEl && evt instanceof SubmitEvent) {
            submitter = evt.submitter
          } else {
            const preventDefault = (evt: Event) => evt.preventDefault()
            formEl.addEventListener('submit', preventDefault)
            cleanupFn = () => {
              formEl.removeEventListener('submit', preventDefault)
            }
          }

          if (
            submitter instanceof HTMLButtonElement ||
            (submitter instanceof HTMLInput && submitter.type === 'submit')
          ) {
            const name = submitter.getAttribute('name')
            if (name) formData.append(name, submitter.value)
          }

          const multipart =
            formEl.getAttribute('enctype') === 'multipart/form-data'
          if (!multipart) {
            headers['Content-Type'] = 'application/x-www-form-urlencoded'
          }

          const formParams = new URLSearchParams(formData as any)
          if (methodSupportsRequestBody(method)) {
            body = multipart ? formData : formParams
          } else {
            for (const [key, value] of formParams) {
              queryParams.append(key, value)
            }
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

        dispatchFetch(STARTED, el, {})

        const source = new EventSource(requestUrl, {
          method,
          headers,
          body,
          signal: controller.signal,
          retry: {
            policy: retryPolicy,
            interval: retryInterval,
            scaler: retryScaler,
            maxWait: retryMaxWait,
            maxCount: retryMaxCount,
          },
          openWhenHidden,
          responseMode: 'any',
        } as NativeEventSourceInit as EventSourceInit)

        let settled = false

        await new Promise<void>((resolve, reject) => {
          let sawHttpError = false
          let retryEvents = 0

          const finish = () => {
            if (settled) return
            settled = true
            source.close()
            resolve()
          }

          const dispatchNonSSE = async (
            dispatchType: string,
            response: Response,
            name: string,
            responseOverrides?: ResponseOverrides,
            ...argNames: string[]
          ) => {
            const argsRaw: WatcherArgs = {
              [name]: await response.text(),
            }
            for (const n of argNames) {
              let v = response.headers.get(`datastar-${kebab(n)}`)
              if (responseOverrides) {
                const o = (responseOverrides as any)[n]
                if (o) v = typeof o === 'string' ? o : JSON.stringify(o)
              }
              if (v) argsRaw[n] = v
            }
            if (!cancelOnDisconnect || el.isConnected) {
              dispatchFetch(dispatchType, el, argsRaw)
            }
          }

          source.addEventListener('response', (evt) => {
            void (async () => {
              const response = (evt as unknown as EventSourceResponseEvent)
                .response
              const status = response.status
              if (status >= 400) {
                sawHttpError = true
                dispatchFetch(ERROR, el, { status: status.toString() })
                return
              }
              if (status !== 200) {
                // 204, redirects, and other terminal statuses.
                finish()
                return
              }

              const ct = response.headers.get('Content-Type')
              if (ct?.includes('text/html')) {
                await dispatchNonSSE(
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
                finish()
                return
              }

              if (ct?.includes('application/json')) {
                await dispatchNonSSE(
                  'datastar-patch-signals',
                  response,
                  'signals',
                  responseOverrides,
                  'onlyIfMissing',
                )
                finish()
                return
              }

              if (ct?.includes('text/javascript')) {
                const script = DOCUMENT.createElement('script')
                const scriptAttributesHeader = response.headers.get(
                  'datastar-script-attributes',
                )

                if (scriptAttributesHeader) {
                  for (const [name, value] of Object.entries(
                    JSON.parse(scriptAttributesHeader),
                  )) {
                    script.setAttribute(name, value as string)
                  }
                }
                const content = await response.text()
                prepareScript(script, content)
                DOCUMENT.head.appendChild(script)
                finish()
                return
              }

              finish()
            })().catch((err) => {
              if (settled) return
              settled = true
              source.close()
              reject(err)
            })
          })

          const onSSEEvent = (evt: Event) => {
            const type = evt.type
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
              dispatchFetch(type, el, argsRaw)
            }
          }

          source.addEventListener('datastar-patch-elements', onSSEEvent)
          source.addEventListener('datastar-patch-signals', onSSEEvent)

          source.addEventListener('error', () => {
            if (settled) return
            if (controller.signal.aborted) {
              finish()
              return
            }
            if (source.readyState === EventSource.CONNECTING) {
              retryEvents++
              dispatchFetch(RETRYING, el, {})
              return
            }
            if (source.readyState === EventSource.CLOSED) {
              if (retryEvents > 0 || !sawHttpError) {
                if (retryEvents > 0) {
                  dispatchFetch(RETRIES_FAILED, el, {})
                }
                finish()
                return
              }
              finish()
              return
            }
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
        if (cleanups.get(cleanupName) === requestCleanup) {
          cleanups.delete(cleanupName)
        }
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
