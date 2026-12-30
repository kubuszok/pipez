package pipez

import hearth.{CrossMacro, CrossMacroBundle}
import pipez.internal.compiletime.PipezMacros

private[pipez] trait PipeDerivationPlatform { self: PipeDerivation.type =>

  @CrossMacro
  def derive[Pipe[_, _], In, Out](implicit
      pipeDerivation: PipeDerivation[Pipe]
  ): Pipe[In, Out] = CrossMacroBundle[PipezMacros](_.deriveDefault[Pipe, In, Out](pipeDerivation))

  @CrossMacro
  def derive[Pipe[_, _], In, Out](
      config: PipeDerivationConfig[Pipe, In, Out]
  )(implicit
      pipeDerivation: PipeDerivation[Pipe]
  ): Pipe[In, Out] = CrossMacroBundle[PipezMacros](_.deriveConfigured[Pipe, In, Out](config)(pipeDerivation))
}
