build:
	echo "building"

test:
	sbt coverage test coverageReport

benchmark:
	scala-cli run . -- benchmark

run:
	scala-cli run . -- coverage -i $TARGET_COV -o console