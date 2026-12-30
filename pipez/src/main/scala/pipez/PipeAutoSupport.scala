package pipez

import hearth.{CrossMacro, CrossMacroBundle}
import pipez.internal.compiletime.PipezMacros

/** Mix-in providing `derive` method for automatic `Pipe` derivation allowing recursion but not custom configuration */
trait PipeAutoSupport[Pipe[_, _]] {

  /** Derives `Pipe[In, Out]` using default settings, defined as implicit */
  @CrossMacro
  implicit def deriveAutomatic[In, Out](implicit
      pipeDerivation: PipeDerivation[Pipe]
  ): Pipe[In, Out] = CrossMacroBundle[PipezMacros](_.deriveDefault[Pipe, In, Out](pipeDerivation))
}
