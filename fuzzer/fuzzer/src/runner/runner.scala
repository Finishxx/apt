package fuzzer
package runner

import generator.CString
import runner.ExecutionResult.*

type ExecutionId = Int

type Program = os.Path

type Runner = (Program, CString, ExecutionId) => ExecutionResult

extension (int: Int) private def toMillis: Long = int * 100

// 143 = 128 + 15 (SIGTERM)
val timeoutExitCode: Int = 143

enum ExecutionResult(input: CString):
  case Success(input: CString, duration: Long) extends ExecutionResult(input)
  case Hang(input: CString, timeoutSeconds: Int) extends ExecutionResult(input)
  case Crash(input: CString, duration: Long, exitCode: Int, output: String)
      extends ExecutionResult(input)

def runProgramStdin(
  program: os.Path,
  input: CString,
  executionId: ExecutionId,
  timeoutSeconds: Int = -1
): ExecutionResult =
  val startTime = System.nanoTime()
  val callResult = os.call(
    cmd = program,
    stdin = input,
    timeout = timeoutSeconds.toMillis,
    check = false
  )
  val duration = System.nanoTime() - startTime

  collectResults(input, callResult, timeoutSeconds, duration)

def runProgramFile(
  program: Program,
  input: CString,
  executionId: ExecutionId,
  programInputDir: os.Path,
  timeoutSeconds: Int = -1,
  removeFileAfter: Boolean = true
): ExecutionResult =
  // Prepare the input file
  val inputFile: os.Path = programInputDir / executionId.toString
  os.write(inputFile, input, createFolders = true)
  // Start and time process
  val startTime = System.nanoTime()
  val callResult =
    os.call(
      cmd = (program, s"$inputFile"),
      timeout = timeoutSeconds.toMillis,
      check = false
    )
  val duration = System.nanoTime() - startTime

  if removeFileAfter then os.remove(inputFile) // cleanup
  collectResults(input, callResult, timeoutSeconds, duration)

private def collectResults(
  input: CString,
  result: os.CommandResult,
  timeoutSeconds: Int,
  duration: Long
): ExecutionResult =
  result.exitCode match
    case 0                                       => Success(input, duration)
    case exitCode if exitCode == timeoutExitCode => Hang(input, timeoutSeconds)
    case exitCode => Crash(input, duration, exitCode, result.err.toString)
