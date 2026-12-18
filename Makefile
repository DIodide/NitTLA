JAVA ?= java
TLA_JAR ?= .tools/tla2tools.jar

.PHONY: check check-witness setup parse editor clean

check: $(TLA_JAR)
	$(JAVA) -XX:+UseParallelGC -cp $(TLA_JAR) tlc2.TLC -workers 1 -metadir states/NitMVP -config NitMVP.cfg NitMVP.tla
	$(JAVA) -XX:+UseParallelGC -cp $(TLA_JAR) tlc2.TLC -workers 1 -metadir states/GitRemote -config GitRemote.cfg GitRemote.tla
	$(JAVA) -XX:+UseParallelGC -cp $(TLA_JAR) tlc2.TLC -workers 1 -metadir states/NitTLA -config NitTLA.cfg NitTLA.tla

setup: $(TLA_JAR)

.tools/tla2tools.jar: scripts/setup-tools.sh
	./scripts/setup-tools.sh

parse: $(TLA_JAR)
	$(JAVA) -cp $(TLA_JAR) tla2sany.SANY NitMVP.tla
	$(JAVA) -cp $(TLA_JAR) tla2sany.SANY GitRemote.tla
	$(JAVA) -cp $(TLA_JAR) tla2sany.SANY NitTLA.tla

editor: setup
	code . NitMVP.tla

clean:
	rm -rf states

check-witness: $(TLA_JAR)
	TLA_JAR="$(TLA_JAR)" dune exec test/verification/verify.exe
