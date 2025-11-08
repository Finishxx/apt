package fuzzer
package oracle

import runner.ExecutionResult

import scala.util.matching.Regex

// AI mostly generated this file because I didn't know where to go next at the time

trait Oracle:
  def classify(result: ExecutionResult): Option[BugSignature]
  def check(result: ExecutionResult, seenBugs: Set[BugSignature]): OracleVerdict

/** Unique bug signature used for de-duplicating */
enum BugSignature:
  case ReturnCode(code: Int)
  case HeapAsan(file: String, line: Int)
  case StackAsan(file: String, line: Int)
  case Timeout

/** The verdict from the oracle after checking a result */
enum OracleVerdict:
  case Pass
  case Hang
  case Crash(sig: BugSignature, isNew: Boolean)

object AsanOracle extends Oracle:

  private val heapAssanRegex: Regex =
    """(heap-buffer-overflow) on address .* at (.*):(\d+)""".r

  private val stackAsanRegex: Regex =
    """(stack-buffer-overflow) on address .* at (.*):(\d+)""".r

  /**
   * Classifies a raw execution result into an optional BugSignature. This is a
   * pure function, public so the minimizer can use it.
   *
   * @param result
   *   The result from the runner.
   * @return
   *   Some(BugSignature) if it's a bug, None if it's a pass.
   */
  def classify(result: ExecutionResult): Option[BugSignature] =
    result match
      case ExecutionResult.Success(_, _) => None
      case ExecutionResult.Hang(_, _)    => Some(BugSignature.Timeout)
      case ExecutionResult.Crash(_, _, exitCode, output) =>
        // ASAN errors are more specific, so check for them first.
        stackAsanRegex.findFirstMatchIn(output) match
          case Some(m) =>
            Some(
              BugSignature.StackAsan(
                file = m.group(2),
                line = m.group(3).toInt
              )
            )
        heapAssanRegex.findFirstMatchIn(output) match
          case Some(m) =>
            Some(
              BugSignature.HeapAsan(
                file = m.group(2),
                line = m.group(3).toInt
              )
            )
          case None =>
            // Fallback to the return code if no ASAN match.
            Some(BugSignature.ReturnCode(exitCode))

  /**
   * Checks a result against the set of already-seen bugs. This is a pure
   * function and does NOT modify seenBugs.
   *
   * @param result
   *   The result from the runner.
   * @param seenBugs
   *   The set of bugs found *so far* in the campaign.
   * @return
   *   An OracleVerdict telling the caller what happened.
   */
  def check(
    result: ExecutionResult,
    seenBugs: Set[BugSignature]
  ): OracleVerdict =
    classify(result) match
      case None                             => OracleVerdict.Pass
      case Some(sig @ BugSignature.Timeout) => OracleVerdict.Hang
      case Some(sig) =>
        OracleVerdict.Crash(sig, isNew = !seenBugs.contains(sig))
