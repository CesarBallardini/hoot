repl.wasm: repl.scm
	../../pre-inst-env guild compile-wasm -o $@ $<

run-guile: repl.wasm
	../../pre-inst-env guile --no-auto-compile boot-repl.scm

run-node: repl.wasm
	node boot-repl.js
