package fuzzer

import cli.{FuzzerConfig, InputType}
import generator.{CString, Generator, randomCString}
import minimize.Minimizer
import oracle.{AsanOracle, BugSignature, Oracle, OracleVerdict}
import runner.{
  ExecutionId,
  ExecutionResult,
  Program,
  Runner,
  runProgramFile,
  runProgramStdin
}

case class Statistics()

def fuzzerMain(config: FuzzerConfig): Unit =
  // In your main fuzzer logic

  // --- State is managed here, in the main loop ---
  var seenBugs: Set[BugSignature] = Set()
  var statistics = ??? // Your Statistics case class
  var keepRunning = true

  val runner: Runner = (program: Program, input: CString, id: ExecutionId) =>
    config.inputType match
      case InputType.File =>
        runProgramFile(program, input, id, config.output / "programInputDir")
      case InputType.Stdin => runProgramStdin(program, input, id)

  val oracle: Oracle = AsanOracle
  val generator: Generator = randomCString
  // TODO: Add sys.addShutdownHook { keepRunning = false; saveStatistics(...) }
  // TODO: val runner = ... (partially applied runProgramFile or runProgramStdin)

  // --- Main Fuzzer Loop ---
  while keepRunning do
    val inputMaxSize: Int = 100
    val input = generator(inputMaxSize, (1 to 255).map(_.toByte))

    // 1. RUN
    val result = ??? // runner.run(config.program, input, ...)

    // 2. CHECK (Functional)
    val verdict = oracle.check(result, seenBugs)

    // 3. ACT
    verdict match
      case OracleVerdict.Pass =>
      // update stats (e.g., successful runs)

      case OracleVerdict.Hang =>
      // update stats
      // TODO: Save hang report

      case OracleVerdict.Crash(sig, isNew) =>
        // update stats
        if isNew then
          // We found a new, unique bug!
          seenBugs = seenBugs + sig

          var finalInput = input

          if config.minimize then
            // 4. MINIMIZE (Functional)

            // Create the "test" function for the minimizer
            val testFunc = (inputToTest: CString) =>
              val testResult =
                ??? // runner.run(config.program, inputToTest, ...)
              // Does this smaller input produce the *exact same* bug?
              oracle.classify(testResult).contains(sig)

          // Minimize
