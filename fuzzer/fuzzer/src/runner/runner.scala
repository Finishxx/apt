package fuzzer
package runner

import cli.FuzzerConfig
import generator.CString
import runner.ExecutionResult.*

import os.CommandResult

type ExecutionId = Int

type Program = os.Path

type Runner = (Program, CString, ExecutionId) => ExecutionResult

extension (int: Int) private def toMillis: Long = int * 100

// 143 = 128 + 15 (SIGTERM)
val timeoutExitCode: Int = 143

enum ExecutionResult(input: CString):
  case Success(input: CString) extends ExecutionResult(input)
  case Hang(input: CString, timeoutSeconds: Int) extends ExecutionResult(input)
  case Crash(input: CString, exitCode: Int, output: String)
      extends ExecutionResult(input)

def runProgramStdin(
  program: os.Path,
  input: CString,
  executionId: ExecutionId,
  timeoutSeconds: Int = 0
): ExecutionResult =
  val callResult = os.call(
    cmd = program,
    stdin = input,
    timeout = timeoutSeconds.toMillis,
    check = false
  )
  collectResults(input, callResult, timeoutSeconds)

def runProgramFile(
  program: Program,
  input: CString,
  executionId: ExecutionId,
  programInputDir: os.Path,
  timeoutSeconds: Int = 0,
  removeFileAfter: Boolean = true
): ExecutionResult =
  val inputFile: os.Path = programInputDir / executionId.toString
  os.write(inputFile, input, createFolders = true)
  val callResult =
    os.call(
      cmd = (program, s"$inputFile"),
      timeout = timeoutSeconds.toMillis,
      check = false
    )
  if removeFileAfter then os.remove(inputFile) // cleanup
  collectResults(input, callResult, timeoutSeconds)

private def collectResults(
  input: CString,
  result: os.CommandResult,
  timeoutSeconds: Int
): ExecutionResult =
  result.exitCode match
    case 0                                       => Success(input)
    case exitCode if exitCode == timeoutExitCode => Hang(input, timeoutSeconds)
    case exitCode => Crash(input, exitCode, result.err.toString)
