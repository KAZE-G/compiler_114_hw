BIN_DIR=bin

all: $(BIN_DIR)
	ocamlc -o $(BIN_DIR)/a.mp3 hw0_1.ml

$(BIN_DIR):
	mkdir -p $(BIN_DIR)

clean:
	rm -rf $(BIN_DIR)
