JAVA ?= java
TLA_JAR := .tools/tla2tools.jar

.PHONY: check setup parse editor clean

check: $(TLA_JAR)
	$(JAVA) -XX:+UseParallelGC -cp $(TLA_JAR) tlc2.TLC -workers 1 -config NitTLA.cfg NitTLA.tla

setup: $(TLA_JAR)

$(TLA_JAR): scripts/setup-tools.sh
	./scripts/setup-tools.sh

parse: $(TLA_JAR)
	$(JAVA) -cp $(TLA_JAR) tla2sany.SANY NitTLA.tla

editor: setup
	code . NitTLA.tla

clean:
	rm -rf states
