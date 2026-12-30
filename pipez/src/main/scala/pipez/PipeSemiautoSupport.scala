package pipez

import hearth.{CrossMacro, CrossMacroBundle}
import pipez.internal.compiletime.PipezMacros

trait PipeSemiautoSupport[Pipe[_, _]] {

  /** Derives `Pipe[In, Out]` using default settings */
  @CrossMacro
  def derive[In, Out](implicit
      pipeDerivation: PipeDerivation[Pipe]
  ): Pipe[In, Out] = CrossMacroBundle[PipezMacros](_.deriveDefault[Pipe, In, Out](pipeDerivation))
}
