package pipez

import hearth.{CrossMacro, CrossMacroBundle}
import pipez.internal.compiletime.PipezMacros

trait PipeSemiautoConfiguredSupport[Pipe[_, _]] {

  @CrossMacro
  def derive[In, Out](
      config: PipeDerivationConfig[Pipe, In, Out]
  )(implicit
      pipeDerivation: PipeDerivation[Pipe]
  ): Pipe[In, Out] = CrossMacroBundle[PipezMacros](_.deriveConfigured[Pipe, In, Out](config)(pipeDerivation))

  object Config {
    def apply[In, Out]: Config[In, Out] = ???
    def empty[In, Out]: Config[In, Out] = ???
  }
  type Config[In, Out] = PipeDerivationConfig[Pipe, In, Out]
}
