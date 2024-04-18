V8_FEATURES=--experimental-wasm-stringref

SUBDIRS = module

SOURCES = 					\
  js-runtime/reflect.wat			\
  js-runtime/wtf8.wat
WASMOBJECTS = $(SOURCES:%.wat=%.wasm)
EXTRA_WAT = test/basic-types.wat
CLEANFILES = $(WASMOBJECTS)
SUFFIXES = .wat .wasm

# The mkdir is necessary for 'make distcheck' since it's building in a
# different directory than the project root.
.wat.wasm:
	$(AM_V_GEN)$(MKDIR_P) $(dir $@) && \
	  $(top_builddir)/pre-inst-env $(GUILD) assemble-wasm -o "$@" "$<"

$(top_builddir)/js-runtime/reflect.wasm: js-runtime/reflect.wat module/hoot/stdlib.scm
	$(AM_V_GEN)$(MKDIR_P) $(dir $@) && \
	  $(top_builddir)/pre-inst-env $(GUILD) assemble-wasm \
	    --stdlib="((@ (hoot stdlib) compute-stdlib) #t)" -o "$@" "$<"

TEST_EXTENSIONS = .scm
SCM_LOG_COMPILER = $(top_builddir)/pre-inst-env $(GUILE)
AM_SCM_LOG_FLAGS = --no-auto-compile -L $(top_srcdir)
JS_LOG_COMPILER = $(top_builddir)/js-test
AM_JS_LOG_FLAGS = $(V8_FEATURES)
CLEANFILES += $(TESTS:test/%.scm=%.log)

TESTS = 					\
  test/test-assignment.scm			\
  test/test-atomics.scm				\
  test/test-bitwise.scm				\
  test/test-bytevectors.scm			\
  test/test-char-prelude.scm			\
  test/test-complex.scm				\
  test/test-constants.scm			\
  test/test-disassemble.scm			\
  test/test-exceptions.scm			\
  test/test-expander.scm			\
  test/test-ffi.scm				\
  test/test-flonums.scm				\
  test/test-fluids.scm				\
  test/test-fractions.scm			\
  test/test-hash-tables.scm			\
  test/test-inline-wasm.scm			\
  test/test-ints.scm				\
  test/test-keywords.scm			\
  test/test-library-group.scm			\
  test/test-lower-globals.scm			\
  test/test-lower-stringrefs.scm		\
  test/test-lower.scm				\
  test/test-number-to-string.scm		\
  test/test-numeric.scm                         \
  test/test-pairs.scm				\
  test/test-ports.scm				\
  test/test-procedures.scm			\
  test/test-promises.scm			\
  test/test-prompts.scm				\
  test/test-read.scm				\
  test/test-records.scm				\
  test/test-string-to-number.scm		\
  test/test-strings.scm				\
  test/test-symbols.scm				\
  test/test-vectors.scm				\
  test/test-vm.scm				\
  test/test-wasm-assembler.scm			\
  test/test-write.scm				\
  #

info_TEXINFOS = doc/hoot.texi
doc_hoot_TEXINFOS = doc/hoot.texi 		\
                    doc/apache-2.0.texi

dvi: # Don't build dvi docs
html-local:
	$(GUILE) --no-auto-compile doc/build-html.scm

jsruntimedir = $(pkgdatadir)/js-runtime
dist_jsruntime_DATA = 				\
  js-runtime/reflect.js
jsruntime_DATA = $(WASMOBJECTS)

EXTRA_DIST = 					\
  $(SOURCES)					\
  $(TESTS)					\
  $(EXTRA_WAT)					\
  bin/eval.scm					\
  bin/call.scm					\
  bin/compile.scm				\
  bootstrap.sh					\
  guix.scm					\
  COPYING					\
  hoot.png					\
  README.md					\
  test/basic-types.wasm				\
  test/load-wasm-and-print.js			\
  test/load-wasm-and-print-primitive.js		\
  test/test-call.js				\
  test/utils.scm				\
  test/fixtures/hello				\
  doc/build-html.scm				\
  doc/hoot.css					\
  examples/project-template/hello.js		\
  examples/project-template/hello.scm		\
  examples/project-template/index.html		\
  examples/project-template/Makefile		\
  examples/project-template/manifest.scm	\
  examples/project-template/hello/document.scm	\
  examples/project-template/hello/element.scm	\
  examples/project-template/README.md		\
  examples/project-template/web-server.scm
