package pipez

import hearth.{CrossMacro, CrossMacroBundle}
import pipez.internal.compiletime.PipezMacros

/** Mix-in providing `derive` method for semiautomatic `Pipe` derivation without recursion and custom configuration */
trait PipeSemiautoConfiguredSupport[Pipe[_, _]] {

  /** Derives `Pipe[In, Out]` using default settings */
  @CrossMacro
  def derive[In, Out](implicit
      pipeDerivation: PipeDerivation[Pipe]
  ): Pipe[In, Out] = CrossMacroBundle[PipezMacros](_.deriveDefault[Pipe, In, Out](pipeDerivation))

  /** Derives `Pipe[In, Out]` using provided settings */
  // Not @CrossMacro: its parameter type is this trait's `Config` alias, which the generated implementation (in the
  // companion object) does not see.
  inline def derive[In, Out](
      inline config: Config[In, Out]
  )(using
      pipeDerivation: PipeDerivation[Pipe]
  ): Pipe[In, Out] = ${
    pipez.internal.compiletime.PipezMacrosImpl3.deriveConfigured[Pipe, In, Out]('config)('pipeDerivation)
  }

  /** Utility useful for providing configuration to macro.
    *
    * Example: `TypeClass.derive(TypeClass.Config[In, Out].enableDiagnostics)`.
    */
  object Config {

    /** Initiates the config object. Should be used ONLY within `TypeClass.derive(...)` */
    def apply[In, Out]: PipeDerivationConfig[Pipe, In, Out] = ???
  }
  type Config[In, Out] = PipeDerivationConfig[Pipe, In, Out]
}
