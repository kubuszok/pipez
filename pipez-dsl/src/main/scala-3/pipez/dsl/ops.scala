package pipez.dsl

import hearth.{CrossMacro, CrossMacroBundle}
import pipez.dsl.internal.DslMacros

extension [From](from: From) {

  inline def convertInto[To](implicit convert: Converter[From, To]): To = convert.convert(from)

  @CrossMacro
  def convertInto[To](config: Converter.Config[From, To]): To =
    CrossMacroBundle[DslMacros](_.deriveAndConvert[From, To](from, config))

  inline def parseFastInto[To](implicit parser: Parser[From, To]): Parser.ParsingResult[To] = parser.parseFast(from)

  @CrossMacro
  def parseFastInto[To](config: Parser.Config[From, To]): Parser.ParsingResult[To] =
    CrossMacroBundle[DslMacros](_.deriveAndParseFast[From, To](from, config))

  inline def parseFullInto[To](implicit parser: Parser[From, To]): Parser.ParsingResult[To] = parser.parseFull(from)

  @CrossMacro
  def parseFullInto[To](config: Parser.Config[From, To]): Parser.ParsingResult[To] =
    CrossMacroBundle[DslMacros](_.deriveAndParseFull[From, To](from, config))

  @CrossMacro
  def patchWith[Patch](patch: Patch): From = CrossMacroBundle[DslMacros](_.deriveAndPatch[From, Patch](from, patch))

  @CrossMacro
  def patchWith[Patch](patch: Patch, config: PatchApplier.Config[Patch, From]): From =
    CrossMacroBundle[DslMacros](_.deriveAndPatchWithConfig[From, Patch](from, patch, config))
}
