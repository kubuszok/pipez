package pipez.dsl

import pipez.dsl.internal.DslMacros

import scala.quoted.{Expr, Quotes, Type}

// Not @CrossMacro: these have to stay top-level extension methods (binary compatibility), and @CrossMacro handles
// implicit classes, not extension blocks.
extension [From](from: From) {

  inline def convertInto[To](implicit convert: Converter[From, To]): To = convert.convert(from)

  inline def convertInto[To](inline config: Converter.Config[From, To]): To =
    ${ OpsMacros.deriveAndConvert[From, To]('from, 'config) }

  inline def parseFastInto[To](implicit parser: Parser[From, To]): Parser.ParsingResult[To] = parser.parseFast(from)

  inline def parseFastInto[To](inline config: Parser.Config[From, To]): Parser.ParsingResult[To] =
    ${ OpsMacros.deriveAndParseFast[From, To]('from, 'config) }

  inline def parseFullInto[To](implicit parser: Parser[From, To]): Parser.ParsingResult[To] = parser.parseFull(from)

  inline def parseFullInto[To](inline config: Parser.Config[From, To]): Parser.ParsingResult[To] =
    ${ OpsMacros.deriveAndParseFull[From, To]('from, 'config) }

  inline def patchWith[Patch](patch: Patch): From =
    ${ OpsMacros.deriveAndPatch[From, Patch]('from, 'patch) }

  inline def patchWith[Patch](patch: Patch, inline config: PatchApplier.Config[Patch, From]): From =
    ${ OpsMacros.deriveAndPatchWithConfig[From, Patch]('from, 'patch, 'config) }
}

private[dsl] object OpsMacros {

  def deriveAndConvert[From: Type, To: Type](from: Expr[From], config: Expr[Converter.Config[From, To]])(using
      q: Quotes
  ): Expr[To] = new DslMacros.Bundle(q).deriveAndConvert[From, To](from, config)

  def deriveAndParseFast[From: Type, To: Type](from: Expr[From], config: Expr[Parser.Config[From, To]])(using
      q: Quotes
  ): Expr[Parser.ParsingResult[To]] = new DslMacros.Bundle(q).deriveAndParseFast[From, To](from, config)

  def deriveAndParseFull[From: Type, To: Type](from: Expr[From], config: Expr[Parser.Config[From, To]])(using
      q: Quotes
  ): Expr[Parser.ParsingResult[To]] = new DslMacros.Bundle(q).deriveAndParseFull[From, To](from, config)

  def deriveAndPatch[From: Type, Patch: Type](from: Expr[From], patch: Expr[Patch])(using q: Quotes): Expr[From] =
    new DslMacros.Bundle(q).deriveAndPatch[From, Patch](from, patch)

  def deriveAndPatchWithConfig[From: Type, Patch: Type](
      from: Expr[From],
      patch: Expr[Patch],
      config: Expr[PatchApplier.Config[Patch, From]]
  )(using q: Quotes): Expr[From] = new DslMacros.Bundle(q).deriveAndPatchWithConfig[From, Patch](from, patch, config)
}
