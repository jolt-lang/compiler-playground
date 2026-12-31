.PHONY: bloodlint bloodbuild bloodtest katamari-test light-cljs-build light-cljs-test katamari-smoke light-cljs-wasm

bloodlint:
	@ci/blood-lint.sh

bloodbuild:
	mkdir -p target/blood-jolt
	blood pkg fetch
	blood build jolt.cli.main --opt 3 --lto thin -o target/blood-jolt/jolt

bloodtest:
	blood pkg fetch
	blood test blood-jolt/src/ --all-reaching --timeout 60

katamari-test:
	blood pkg fetch
	blood test katamari/syntax/src/ katamari/prims/src/ katamari/types/src/ --timeout 60

light-cljs-build:
	mkdir -p light-cljs/target
	blood pkg fetch
	blood build light_cljs.cli.main -o light-cljs/target/light-cljs

light-cljs-test:
	blood pkg fetch
	cd light-cljs && blood test src/ cli/src/ --all-reaching --timeout 60

katamari-smoke: bloodbuild light-cljs-build
	ci/katamari-smoke.sh

light-cljs-wasm:
	blood pkg fetch
	bb light-cljs/playground/build.bb build
	bb light-cljs/playground/build.bb check
	bb light-cljs/scripter/build.bb build
	bb light-cljs/scripter/build.bb check
