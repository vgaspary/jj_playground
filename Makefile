ELM := elm

.PHONY: build build-opt test serve clean

build:
	$(ELM) make src/Main.elm --output=public/app.js

build-opt:
	$(ELM) make src/Main.elm --optimize --output=public/app.js

test:
	mkdir -p build
	$(ELM) make src/TestRunner.elm --output=build/test-runner.js
	node scripts/run-tests.mjs

serve:
	python3 -m http.server 8000 -d public

clean:
	rm -rf public/app.js build/
