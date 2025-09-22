BUILD_DIR?=build
BIN_DIR?=bin
GRAMMAR?=syntax.cf
GHC_BIN=ghc

all:
	$(GHC_BIN) -dynamic --make Main.hs -outputdir $(BUILD_DIR)/main -o $(BIN_DIR)/main
	$(GHC_BIN) -dynamic --make MainDummy.hs -outputdir $(BUILD_DIR)/dummy -o $(BIN_DIR)/dummy
	$(GHC_BIN) -dynamic --make MainFlow.hs -outputdir $(BUILD_DIR)/flow -o $(BIN_DIR)/flow
	$(GHC_BIN) -dynamic --make Test.hs -outputdir $(BUILD_DIR)/Test -o $(BIN_DIR)/Test
	# $(GHC_BIN) -dynamic --make TestLatte.hs -outputdir $(BUILD_DIR)/TestLatte -o $(BIN_DIR)/TestLatte

grammar:
	bnfc $(GRAMMAR) --haskell
	rm -f *.bak
	happy -gca ParSyntax.y
	alex -g LexSyntax.x

clean:
	rm -f *.bak