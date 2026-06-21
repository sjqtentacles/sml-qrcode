# sml-qrcode build
#
#   make            build the test binary with MLton (default)
#   make test       build + run tests under MLton
#   make test-poly  run tests under Poly/ML (use-and-run; no link step)
#   make all-tests  run the suite under both compilers
#   make example    build + run the demo, writing assets/qrcode.png
#   make clean      remove build artifacts

MLTON      ?= mlton
POLY       ?= poly
BIN        := bin
LIB        := lib/github.com/sjqtentacles
TEST_MLB   := test/test.mlb
SRCS       := src/qrcode.sig src/qrcode.sml src/qrcode.mlb \
              $(wildcard $(LIB)/*/*.sml $(LIB)/*/*.sig $(LIB)/*/*.mlb) \
              $(wildcard test/*.sml) $(TEST_MLB)

# Poly/ML use-chain, in dependency order (no native .mlb support).
POLY_USES := \
  use "$(LIB)/sml-inflate/inflate.sig"; \
  use "$(LIB)/sml-inflate/inflate.sml"; \
  use "$(LIB)/sml-color/color.sig"; \
  use "$(LIB)/sml-color/color.sml"; \
  use "$(LIB)/sml-image/image.sig"; \
  use "$(LIB)/sml-image/image.sml"; \
  use "$(LIB)/sml-raster/raster.sig"; \
  use "$(LIB)/sml-raster/raster.sml"; \
  use "src/qrcode.sig"; \
  use "src/qrcode.sml"; \
  use "test/harness.sml"; \
  use "test/support.sml"; \
  use "test/fixtures.sml"; \
  use "test/test_gf.sml"; \
  use "test/test_matrix.sml"; \
  use "test/test_penalty.sml"; \
  use "test/test_image.sml"; \
  use "test/entry.sml"; \
  use "test/main.sml";

.PHONY: all test poly test-poly all-tests example clean

all: $(BIN)/test-mlton

$(BIN)/test-mlton: $(SRCS) | $(BIN)
	$(MLTON) -output $@ $(TEST_MLB)

test: $(BIN)/test-mlton
	$(BIN)/test-mlton

poly test-poly:
	printf '%s\n' '$(POLY_USES)' | $(POLY) -q --error-exit

all-tests: test test-poly

example: $(BIN)/qr-demo
	mkdir -p assets
	./$(BIN)/qr-demo

$(BIN)/qr-demo: $(SRCS) examples/qr_demo.sml examples/sources.mlb | $(BIN)
	$(MLTON) -output $@ examples/sources.mlb

$(BIN):
	mkdir -p $(BIN)

clean:
	rm -f $(BIN)/test-mlton $(BIN)/qr-demo
