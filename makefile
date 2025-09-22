all:
	mkdir -p bin
	make BIN_DIR=../bin BUILD_DIR=../build -C src/
	cp lib/latc_llvm.sh ./latc_llvm
	llvm-as -o ./bin/runtime.bc ./lib/runtime.ll
	# cp bin/main ./latc_llvm

grammar:
	make GRAMMAR=../syntax.cf -C src/ grammar

clean:
	rm -rf build
	rm -rf bin
	rm -f latc_llvm
	make -C src/ clean
	
