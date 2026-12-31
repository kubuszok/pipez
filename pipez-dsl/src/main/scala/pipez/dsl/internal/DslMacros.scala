package pipez.dsl.internal

import hearth.{CrossMacroBundle, MacroCommons}
import pipez.dsl.{Converter, Parser, PatchApplier}

/** `value.convertInto[To](config)` & co.: the derivation macros of `Converter`/`Parser`/`PatchApplier` read the config
  * from the code the user wrote, so the extension methods forward it to them as written, instead of calling them with a
  * config parameter.
  */
@CrossMacroBundle
private[dsl] trait DslMacros { this: MacroCommons =>

  def deriveAndConvert[From: Type, To: Type](
      from: Expr[From],
      config: Expr[Converter.Config[From, To]]
  ): Expr[To] = Expr.quote {
    _root_.pipez.dsl.Converter.derive[From, To](Expr.splice(config)).convert(Expr.splice(from))
  }

  def deriveAndParseFast[From: Type, To: Type](
      from: Expr[From],
      config: Expr[Parser.Config[From, To]]
  ): Expr[Parser.ParsingResult[To]] = Expr.quote {
    _root_.pipez.dsl.Parser.derive[From, To](Expr.splice(config)).parseFast(Expr.splice(from))
  }

  def deriveAndParseFull[From: Type, To: Type](
      from: Expr[From],
      config: Expr[Parser.Config[From, To]]
  ): Expr[Parser.ParsingResult[To]] = Expr.quote {
    _root_.pipez.dsl.Parser.derive[From, To](Expr.splice(config)).parseFull(Expr.splice(from))
  }

  def deriveAndPatch[From: Type, Patch: Type](from: Expr[From], patch: Expr[Patch]): Expr[From] = Expr.quote {
    _root_.pipez.dsl.PatchApplier
      .derive[Patch, From](_root_.pipez.dsl.PatchApplier.Config[Patch, From].addFallbackToValue(Expr.splice(from)))
      .apply(Expr.splice(patch))
  }

  def deriveAndPatchWithConfig[From: Type, Patch: Type](
      from: Expr[From],
      patch: Expr[Patch],
      config: Expr[PatchApplier.Config[Patch, From]]
  ): Expr[From] = Expr.quote {
    _root_.pipez.dsl.PatchApplier
      .derive[Patch, From](Expr.splice(config).addFallbackToValue(Expr.splice(from)))
      .apply(Expr.splice(patch))
  }
}
