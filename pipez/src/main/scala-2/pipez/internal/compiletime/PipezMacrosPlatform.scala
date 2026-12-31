package pipez.internal.compiletime

import hearth.MacroCommonsScala2
import pipez.{Path, PipeDerivation, PipeDerivationConfig}

import scala.annotation.nowarn
import scala.reflect.macros.blackbox

@nowarn("msg=The outer reference in this type test cannot be checked at run time.")
final private[pipez] class PipezMacrosImpl2[P[_, _], In0, Out0](val c: blackbox.Context)(
    pipeTpe: blackbox.Context#Type,
    inTpe: blackbox.Context#Type,
    outTpe: blackbox.Context#Type,
    pd: blackbox.Context#Expr[PipeDerivation[P]]
) extends MacroCommonsScala2
    with PipezMacrosImpl {

  import c.universe.*

  override type Pipe[A, B] = P[A, B]

  implicit override lazy val PipeCtor: Type.Ctor2[Pipe] =
    Type.Ctor2.fromUntyped[P](pipeTpe.asInstanceOf[UntypedType]).asInstanceOf[Type.Ctor2[Pipe]]

  private def pdExpr: Expr[PipeDerivation[Pipe]] = pd.asInstanceOf[Expr[PipeDerivation[Pipe]]]

  implicit override lazy val ctxType: Type[Ctx] =
    UntypedType.toTyped[Ctx](pipeDerivationTypeMember(pdExpr, "Context"))
  override lazy val resultCtor: Type.Ctor1[Res] =
    Type.Ctor1.fromUntyped[Res](pipeDerivationTypeMember(pdExpr, "Result"))

  override lazy val pdAux: Expr[PipeDerivation.Aux[Pipe, Ctx, Res]] =
    castToAux(pdExpr)

  // ---- Entry points ----

  private def wrapType[A](tpe: blackbox.Context#Type): Type[A] =
    c.WeakTypeTag(tpe.asInstanceOf[c.universe.Type]).asInstanceOf[Type[A]]

  def doDeriveDef: Expr[Pipe[In0, Out0]] = {
    implicit val inT: Type[In0] = wrapType[In0](inTpe)
    implicit val outT: Type[Out0] = wrapType[Out0](outTpe)
    deriveDefault[In0, Out0]
  }

  def doDeriveConf(config: c.Expr[PipeDerivationConfig[P, In0, Out0]]): Expr[Pipe[In0, Out0]] = {
    implicit val inT: Type[In0] = wrapType[In0](inTpe)
    implicit val outT: Type[Out0] = wrapType[Out0](outTpe)
    deriveConfigured[In0, Out0](config.asInstanceOf[Expr[PipeDerivationConfig[Pipe, In0, Out0]]])
  }
}

private[pipez] trait PipezMacrosPlatform { this: MacroCommonsScala2 =>

  // Pipez's derivation fixes the type class (and its Context/Result) for a whole expansion as type members, so each
  // expansion builds its own cake on the same context.
  protected def derivePipe[P[_, _], In, Out](
      pipeDerivation: Expr[PipeDerivation[P]],
      config: Option[Expr[PipeDerivationConfig[P, In, Out]]]
  )(implicit P: Type.Ctor2[P], In: Type[In], Out: Type[Out]): Expr[P[In, Out]] = {
    val impl = new PipezMacrosImpl2[P, In, Out](c)(P.asUntyped, In.tpe, Out.tpe, pipeDerivation)
    val result = config match {
      case Some(cfg) => impl.doDeriveConf(cfg.asInstanceOf[impl.c.Expr[PipeDerivationConfig[P, In, Out]]])
      case None      => impl.doDeriveDef
    }
    result.asInstanceOf[Expr[P[In, Out]]]
  }
}
