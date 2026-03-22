NIM     := $(shell which nim 2>/dev/null || echo $(HOME)/.choosenim/toolchains/nim-2.2.8/bin/nim)
BIN     := src/nimbase
MKDEMO  := tools/mkdemo
DB      := examples/customers.sqlite

.PHONY: all build demo run clean

all: build demo

build: $(BIN)

$(BIN): src/nimbase.nim src/ast.nim src/lexer.nim src/parser.nim \
        src/scope.nim src/builtins.nim src/interpreter.nim src/workarea.nim \
        src/tui/screen.nim src/tui/getsay.nim src/tui/browse.nim src/tui/menu.nim
	$(NIM) c src/nimbase.nim

demo: $(DB)

$(DB): $(MKDEMO)
	$(MKDEMO) $(DB)

$(MKDEMO): tools/mkdemo.nim
	$(NIM) c tools/mkdemo.nim

run: build demo
	cd examples && ../src/nimbase demo.prg

clean:
	rm -f $(BIN) $(MKDEMO) $(DB)
	rm -rf nimcache tools/nimcache src/nimcache
