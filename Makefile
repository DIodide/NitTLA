JAVA ?= java
TLA_JAR := .tools/tla2tools-1.7.4.jar

.PHONY: check setup parse toolbox clean

check: $(TLA_JAR)
	$(JAVA) -XX:+UseParallelGC -cp $(TLA_JAR) tlc2.TLC -workers 1 -config NitTLA.cfg NitTLA.tla

setup: $(TLA_JAR)

$(TLA_JAR): scripts/setup-tools.sh
	./scripts/setup-tools.sh

parse: $(TLA_JAR)
	$(JAVA) -cp $(TLA_JAR) tla2sany.SANY NitTLA.tla

toolbox:
	open -a 'TLA+ Toolbox'

clean:
	rm -rf states
