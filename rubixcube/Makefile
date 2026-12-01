
STRYKER_DIR = target/stryker4s-report

test:
	sbt clean coverage test coverageReport

test-open:
	xdg-open target/scala-3.10.0/scoverage-report/index.html

stryker:
	rm -rf $(STRYKER_DIR)
	sbt stryker

stryker-open:
	xdg-open "$$(ls -td $(STRYKER_DIR)/*/ | head -1)index.html"
