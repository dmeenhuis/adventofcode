package adventofcode
package utilities

object Utilities:
  extension [A](a: A)
    def dump: A =
      pprint.log(a, height = 10000)

      sys.exit(1)
