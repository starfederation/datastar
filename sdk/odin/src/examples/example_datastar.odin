/* EXAMPLE Based on the FIRST VERSION of Datastar SDK Written by Delaney Gillilan for Tina (Peter Mbanugo)
All Credit to Delaney Gillilan */

package example_datastar

import datastar ".."
import "core:fmt"
import http "core:http/server"
import "core:strings"
import "core:terminal"
import "core:time"


HELLO_MESSAGE :: "Hellope World!"
DATASTAR_CDN_URL :: "https://cdn.jsdelivr.net/gh/starfederation/datastar@v1.0.1/bundles/datastar.js"
ODIN_LOGO_URL :: "https://cdn.jsdelivr.net/npm/simple-icons@latest/icons/odin.svg"
SILKSCREEN_CSS_URL :: "https://fonts.googleapis.com/css2?family=Silkscreen:wght@400;700&display=swap"

Store :: struct {
	Interval:       u32 `json:"interval"`,
	LastClassIndex: int `json:"lastClassIndex"`,
}

Hello_State :: struct {
	store:      Store,
	next_index: u32,
	streaming:  bool,
}

hello_state: Hello_State

INDEX_HTML ::
	`<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Odin Datastar Hello World</title>
<script type="module" src="` +
	DATASTAR_CDN_URL +
	`"></script>
<style>
@import url('` +
	SILKSCREEN_CSS_URL +
	`');
:root{color-scheme:light dark;font-family:-apple-system,system-ui,sans-serif;--font-pixel:Silkscreen,sans-serif;--red-6:oklch(57.7% .245 27.325);--orange-6:oklch(64.6% .222 41.116);--green-6:oklch(62.7% .194 149.214);--blue-6:oklch(54.6% .245 262.881);--purple-6:oklch(55.8% .288 302.321);--_color:var(--blue-6)}
body{margin:0;padding:2rem;background:Canvas;color:CanvasText}main{max-width:64rem;margin:0 auto;display:grid;gap:1.5rem}.hero{display:grid;justify-items:center;gap:.75rem;text-align:center}.odin-logo{width:clamp(4rem,12vw,7rem);height:auto;filter:brightness(0) invert(1) drop-shadow(0 0 1.25rem color-mix(in oklab,var(--blue-6) 45%,transparent))}section{border:1px solid color-mix(in oklab,CanvasText 20%,transparent);border-radius:.75rem;padding:1.25rem}.grid{display:grid;grid-template-columns:minmax(0,1fr) minmax(20rem,1fr);gap:1rem;align-items:start}label,input,button{font:inherit}input{max-width:8rem;padding:.45rem .6rem}button{padding:.5rem .85rem;border:0;border-radius:.5rem;background:#2563eb;color:white;cursor:pointer}button:disabled,input:disabled{opacity:.6;cursor:wait}
#message{font-family:var(--font-pixel);font-size:clamp(2rem,8vw,5rem);font-weight:400;line-height:1.1;letter-spacing:.12em;text-transform:uppercase;-webkit-font-smoothing:none;-moz-osx-font-smoothing:auto;margin:1rem 0 0;background:var(--_color);background-clip:text;-webkit-background-clip:text;-webkit-text-fill-color:transparent}.success{--_color:linear-gradient(to right in oklab,var(--red-6),var(--orange-6),var(--green-6),var(--blue-6))}.warning{--_color:linear-gradient(to right in oklab,var(--orange-6),var(--green-6),var(--blue-6),var(--purple-6))}.error{--_color:linear-gradient(to right in oklab,var(--red-6),var(--orange-6),var(--purple-6))}.sse{--_color:linear-gradient(to right in oklab,var(--red-6),var(--orange-6),var(--green-6),var(--blue-6),var(--purple-6))}
.console{margin:0;min-height:18rem;max-height:26rem;overflow:auto;background:#0b1020;color:#d1e7ff;border-radius:.75rem;padding:0}.console header{position:sticky;top:0;padding:.75rem 1rem;background:#111827;color:white}.console div{padding:1rem}code{color:inherit;white-space:pre-wrap}@media(max-width:760px){.grid{grid-template-columns:1fr}}
</style>
</head>
<body>
<main>
  <header class="hero">
    <img class="odin-logo" alt="Odin logo" src="` +
	ODIN_LOGO_URL +
	`">
    
    <h1>ODIN Datastar SDK — Hello World</h1>
    <h2>Supporting Official HTTP Server Core Package</h2>

  </header>
  <section id="hello">
    <div class="grid">
      <div>
        <p>Datastar accepts <code>text/html</code> and <code>text/event-stream</code> content types, so the backend can send HTML patches or progressive SSE patches.</p>
        <p>Try <strong>0</strong> and <strong>400</strong> millisecond intervals.</p>
        <div data-signals:last-class-index="-1" data-signals:fetching="false">
          <label for="interval">Interval in ms:</label>
          <div>
            <input data-bind:interval data-attr:disabled="$fetching" id="interval" type="number" step="100" min="0" max="1000" value="400">
            <button class="info" data-on:click="message.innerHTML = networkResponse.innerHTML = '&nbsp;'; @get('/api/hello-world')" data-indicator:fetching data-attr:disabled="$fetching">Start</button>
          </div>
        </div>
        <h3 id="message">Hello world!</h3>
      </div>
      <div>
        <pre class="console"><header>Network Response</header><div id="networkResponse"></div></pre>
      </div>
    </div>
  </section>
  <div>
    <code data-json-signals>
    </code>
  </div>
</main>
</body>
</html>
`

index :: proc(ctx: ^http.Ctx) {
	http.respond_bytes(ctx, transmute([]u8)string(INDEX_HTML))
}

health :: proc(ctx: ^http.Ctx) {
	http.respond_plain(ctx, "ok")
}

message: string
next_index: u32
ctx: ^http.Ctx

print_nice :: proc(text: string, loc := #caller_location) {
	text_length: int = len(text)
	sep := strings.repeat("=", text_length + 4)
	fmt.println(sep)
	fmt.printfln("| %v |", text)
	fmt.println(sep)
	fmt.println(loc)

}

animation_test :: proc(ctx: ^http.Ctx) {
	sse := datastar.server_sent_event_generator(ctx)
	b: strings.Builder
	sb := strings.builder_init(&b)
	message := "Testing double `animation` SSE DataStar"
	index: int = 1
	elements := strings.to_string(b)
	on_sent :: proc(_: ^http.Ctx, _: http.Send_Error) {
		time.sleep(500 * time.Millisecond)
	}

	for index <= len(message) {
		strings.write_string(&b, "<div id='animation-area'><h1>")
		strings.write_string(&b, message[:index])
		strings.write_string(&b, "</h1></div>")
		elements := strings.to_string(b)
		if message[index - 1] == ' ' {
			index += 1
			strings.builder_reset(&b)
			continue
		}
		datastar.patch_elements(ctx, &sse, elements, on_sent = on_sent)
		index += 1
		strings.builder_reset(&b)
	}
}

hello_world :: proc(ctx: ^http.Ctx) {
	event := ctx.res._state

	hello_state = Hello_State{}
	if err := datastar.read_signals(ctx, &hello_state.store); err != .None {
		http.respond_plain(ctx, "invalid datastar signals")
	}

	if hello_state.store.Interval == 0 {
		print_nice("hello_state.store.Interval")
		fmt.println(hello_state.store.Interval)

		sse := datastar.server_sent_event_generator(ctx)
		hello_state.streaming = false
		classes := []string{"success", "warning", "error"}
		class_index := hello_state.store.LastClassIndex + 1
		if class_index >= len(classes) || class_index < 0 do class_index = 0
		datastar.patch_elements(ctx, &sse, hello_element(HELLO_MESSAGE, classes[class_index]))

		code_buffer := make([]u8, 512, context.temp_allocator)
		datastar.patch_elements(
			ctx,
			&sse,
			fmt.bprintf(
				code_buffer,
				`<code>HTTP/1.1 200 OK<br>Content-Type: text/html<br><br>&lt;h3 id="message"&gt;%s&lt;/h3&gt;</code>`,
				HELLO_MESSAGE,
			),
			datastar.Patch_Elements_Options{selector = "#networkResponse", mode = .Inner},
		)

		signal_buffer: [64]u8
		datastar.patch_signals(
			ctx,
			&sse,
			fmt.bprintf(signal_buffer[:], `{{"lastClassIndex": %d}}`, class_index),
		)
		fmt.println("Class Index", class_index)
		http.respond(ctx)
	} else {
		sse := datastar.server_sent_event_generator(ctx)

		hello_state.streaming = true

		datastar.patch_elements(
			ctx,
			&sse,
			`<code>HTTP/1.1 200 OK<br>Content-Type: TEST text/event-stream<br><br></code>`,
			datastar.Patch_Elements_Options{selector = "#networkResponse", mode = .Inner},
		)

		for hello_state.streaming == true {
			on_sent :: proc(ctx: ^http.Ctx, err: http.Send_Error) {
				time.sleep(time.Millisecond * time.Duration(hello_state.store.Interval))
			}

			message = string(HELLO_MESSAGE)
			next_index = hello_state.next_index
			for next_index < u32(len(message)) && message[next_index] == ' ' {
				next_index += 1
			}
			if next_index >= u32(len(message)) {
				hello_state.streaming = false
			}

			hello_state.next_index = next_index + 1
			msg := message[:int(next_index)]
			datastar.patch_elements(ctx, &sse, hello_element(msg, "sse"), on_sent = on_sent)

			code_buffer := make([]u8, 512, context.temp_allocator)
			datastar.patch_elements(
				ctx,
				&sse,
				fmt.bprintf(
					code_buffer,
					`<code>event: datastar-patch-elements<br>data: elements &lt;h3 id="message"&gt;%s&lt;/h3&gt;<br><br></code>`,
					msg,
				),
				datastar.Patch_Elements_Options{selector = "#networkResponse", mode = .Append},
			)

			datastar.execute_script(
				ctx,
				&sse,
				"networkResponse.scrollTop = networkResponse.scrollHeight",
			)
		}
		datastar.execute_script(
			ctx,
			&sse,
			"console.log('Testing the execute_script bit'); alert('Yo, I am being called now!')",
		)
		http.respond(ctx)
	}
}

hello_element :: proc(message: string, class: string) -> string {
	buffer := make([]u8, 256, context.temp_allocator)
	return fmt.bprintf(buffer, `<h3 id="message" class="%s">%s</h3>`, class, message)
}

main :: proc() {

	// ROUTER
	r := http.router_make()
	defer http.router_destroy(r)

	// ROUTES
	http.route_get(&r, "/", index)
	http.route_get(&r, "/health", health)
	http.route_get(&r, "/api/hello-world", hello_world)
	http.route_get(&r, "/animation", animation_test)

	// SERVER
	port := 8080
	s := http.server_make({handlers = {http.logged, http.router(&r)}, port = port})

	terminal.set_termination_handler(proc "contextless" (server: rawptr) -> bool {
			return http.shutdown_async((^http.Server)(server))
		}, rawptr(&s))
	defer terminal.set_termination_handler(nil, nil)

	err_listen_serve := http.listen_and_serve(&s)
	fmt.assertf(err_listen_serve == nil, "server error: %v", err_listen_serve)
}
