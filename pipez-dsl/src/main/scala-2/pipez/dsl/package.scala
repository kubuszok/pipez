package pipez

import hearth.{CrossMacro, CrossMacroBundle}
import pipez.dsl.internal.DslMacros

import scala.language.experimental.macros

package object dsl {

  implicit final class ConversionOps[From](private val from: From) extends AnyVal {

    /** Converts values without possibility to fail using default configuration */
    @inline def convertInto[To](implicit convert: Converter[From, To]): To = convert.convert(from)

    /** Converts values without possibility to fail using provided configuration */
    @CrossMacro
    def convertInto[To](config: Converter.Config[From, To]): To =
      CrossMacroBundle[DslMacros](_.deriveAndConvert[From, To](from, config))

    /** Converts values with possibility to fail-fast using default configuration */
    @inline def parseFastInto[To](implicit parser: Parser[From, To]): Parser.ParsingResult[To] = parser.parseFast(from)

    /** Converts values with possibility to fail-fast using provided configuration */
    @CrossMacro
    def parseFastInto[To](config: Parser.Config[From, To]): Parser.ParsingResult[To] =
      CrossMacroBundle[DslMacros](_.deriveAndParseFast[From, To](from, config))

    /** Converts values with possibility to full-error-aggregation using default configuration */
    @inline def parseFullInto[To](implicit parser: Parser[From, To]): Parser.ParsingResult[To] = parser.parseFull(from)

    /** Converts values with possibility to full-error-aggregation using provided configuration */
    @CrossMacro
    def parseFullInto[To](config: Parser.Config[From, To]): Parser.ParsingResult[To] =
      CrossMacroBundle[DslMacros](_.deriveAndParseFull[From, To](from, config))

    /** Updates value with corresponding values from patch value using default configuration */
    @CrossMacro
    def patchWith[Patch](patch: Patch): From = CrossMacroBundle[DslMacros](_.deriveAndPatch[From, Patch](from, patch))

    /** Updates value with corresponding values from patch value using provided configuration */
    @CrossMacro
    def patchWith[Patch](patch: Patch, config: PatchApplier.Config[Patch, From]): From =
      CrossMacroBundle[DslMacros](_.deriveAndPatchWithConfig[From, Patch](from, patch, config))

    @inline def __from: From = from
  }
}
