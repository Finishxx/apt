
build:
	./mill fuzzer.scoverage.compile

test: build
	./mill fuzzer.test
# The measurement data is by default available at out/fuzzer/scoverage/data/dest, the html report is saved in out/fuzzer/scoverage/htmlReport.dest/, and the xml report is saved in out/fuzzer/scoverage/xmlReport.dest/.
	./mill fuzzer.scoverage.htmlReport
run:
	./mill fuzzer --program $FUZZER_PROG --output $RESULT_FUZZ --minimize $MINIMIZE --input $INPUT
#	run the fuzzer on binary specified by environment variable FUZZED_PROG and output the results in the directory specified by environment variable RESULT_FUZZ. The binaries provided to your fuzzer will be already compiled with the address sanitizer. Other environment variables that can be set by me (the grading script!) before calling target run:
#	MIMIMIZE=[0|1] to activate or deactivate the minimization. If minimization is deactivated, you do not have to have the fields related to the minimization in the results.
#	INPUT=[stdin|file]; if INPUT is stdin, then your program should fuzzer should send inputs through stdin to the fuzzed program. If INPUT=file, it should send them by creating a file and passing it as the first argument of the fuzzed program.
#	TIMEOUT is another variable that gives you the timeout in seconds before your fuzzer will be asked to stop. You do not necessarily have to take it into account as your fuzzer will be killed by the grader after the timeout anyway.
