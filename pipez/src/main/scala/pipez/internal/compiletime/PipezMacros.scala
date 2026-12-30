package pipez.internal.compiletime

import hearth.{CrossMacroBundle, MacroCommons}
import pipez.{PipeDerivation, PipeDerivationConfig}

@CrossMacroBundle
private[pipez] trait PipezMacros { this: MacroCommons & PipezMacrosPlatform =>

  def deriveDefault[P[_, _], In, Out](
      pipeDerivation: Expr[PipeDerivation[P]]
  )(implicit P: Type.Ctor2[P], In: Type[In], Out: Type[Out]): Expr[P[In, Out]] =
    derivePipe[P, In, Out](pipeDerivation, None)

  def deriveConfigured[P[_, _], In, Out](
      config: Expr[PipeDerivationConfig[P, In, Out]]
  )(
      pipeDerivation: Expr[PipeDerivation[P]]
  )(implicit P: Type.Ctor2[P], In: Type[In], Out: Type[Out]): Expr[P[In, Out]] =
    derivePipe[P, In, Out](pipeDerivation, Some(config))

  /** Implemented by [[PipezMacrosPlatform]]. */
  protected def derivePipe[P[_, _], In, Out](
      pipeDerivation: Expr[PipeDerivation[P]],
      config: Option[Expr[PipeDerivationConfig[P, In, Out]]]
  )(implicit P: Type.Ctor2[P], In: Type[In], Out: Type[Out]): Expr[P[In, Out]]
}
