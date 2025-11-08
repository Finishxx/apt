package fuzzer
package minimize

import generator.CString
import runner.Runner

type Minimizer = (Runner, CString) => CString

/** Minimizes the given input using delta debugging */
def minimize(runner: Runner, input: CString): CString = ???
