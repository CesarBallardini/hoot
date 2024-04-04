foohello.wasm: hello.scm
	guild compile-wasm -L . -o $@ $<

serve: hello.wasm
	guile web-server.scm
