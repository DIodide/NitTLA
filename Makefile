JAVA ?= java
TLA_JAR ?= .tools/tla2tools.jar

.PHONY: check check-witness setup parse editor clean

check: $(TLA_JAR)
	$(JAVA) -XX:+UseParallelGC -cp $(TLA_JAR) tlc2.TLC -workers 1 -config NitMVP.cfg NitMVP.tla

setup: $(TLA_JAR)

.tools/tla2tools.jar: scripts/setup-tools.sh
	./scripts/setup-tools.sh

parse: $(TLA_JAR)
	$(JAVA) -cp $(TLA_JAR) tla2sany.SANY NitMVP.tla

editor: setup
	code . NitMVP.tla

clean:
	rm -rf states

check-witness: $(TLA_JAR)
	TLA_JAR="$(TLA_JAR)" dune exec test/verification/verify.exe
