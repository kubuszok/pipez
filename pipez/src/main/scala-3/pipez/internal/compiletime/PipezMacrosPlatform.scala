package pipez.internal.compiletime

import hearth.MacroCommonsScala3
import pipez.{Path, PipeDerivation, PipeDerivationConfig}

import scala.annotation.nowarn

import scala.quoted.{Expr as SQExpr, Quotes, Type as SQType}

final private[pipez] class PipezMacrosImpl3[P[_, _], In0, Out0](q: Quotes)(
    pipeTypeQ: SQType[P],
    inTypeQ: SQType[In0],
    outTypeQ: SQType[Out0],
    pdQ: SQExpr[PipeDerivation[P]]
) extends MacroCommonsScala3(using q),
      PipezMacrosImpl {

  import quotes.*
  import quotes.reflect.*

  override type Pipe[A, B] = P[A, B]

  @nowarn("msg=Infinite loop|unused") implicit override lazy val PipeCtor: Type.Ctor2[Pipe] = {
    val pipeTypeRepr = TypeRepr.of(using pipeTypeQ)
    Type.Ctor2.fromUntyped[P](pipeTypeRepr.asInstanceOf[UntypedType]).asInstanceOf[Type.Ctor2[Pipe]]
  }

  private def pdExpr: Expr[PipeDerivation[Pipe]] = pdQ.asInstanceOf[Expr[PipeDerivation[Pipe]]]

  implicit override lazy val ctxType: Type[Ctx] =
    UntypedType.toTyped[Ctx](pipeDerivationTypeMember(pdExpr, "Context"))

  override lazy val resultCtor: Type.Ctor1[Res] =
    Type.Ctor1.fromUntyped[Res](pipeDerivationTypeMember(pdExpr, "Result"))

  override lazy val pdAux: Expr[PipeDerivation.Aux[Pipe, Ctx, Res]] =
    castToAux(pdExpr)

  // ---- Forwarding entry points ----

  def doDeriveDef: Expr[Pipe[In0, Out0]] = {
    implicit val inT: Type[In0] = inTypeQ.asInstanceOf[Type[In0]]
    implicit val outT: Type[Out0] = outTypeQ.asInstanceOf[Type[Out0]]
    deriveDefault[In0, Out0]
  }

  def doDeriveConf(config: Expr[PipeDerivationConfig[P, In0, Out0]]): Expr[Pipe[In0, Out0]] = {
    implicit val inT: Type[In0] = inTypeQ.asInstanceOf[Type[In0]]
    implicit val outT: Type[Out0] = outTypeQ.asInstanceOf[Type[Out0]]
    deriveConfigured[In0, Out0](config.asInstanceOf[Expr[PipeDerivationConfig[Pipe, In0, Out0]]])
  }
}

private[pipez] trait PipezMacrosPlatform { this: MacroCommonsScala3 =>

  // Pipez's derivation fixes the type class (and its Context/Result) for a whole expansion as type members, so each
  // expansion builds its own cake on the same Quotes.
  protected def derivePipe[P[_, _], In, Out](
      pipeDerivation: Expr[PipeDerivation[P]],
      config: Option[Expr[PipeDerivationConfig[P, In, Out]]]
  )(implicit P: Type.Ctor2[P], In: Type[In], Out: Type[Out]): Expr[P[In, Out]] = {
    val pipeType = P.asUntyped.asInstanceOf[quotes.reflect.TypeRepr].asType.asInstanceOf[SQType[P]]
    val impl = new PipezMacrosImpl3[P, In, Out](quotes)(
      pipeType,
      In.asInstanceOf[SQType[In]],
      Out.asInstanceOf[SQType[Out]],
      pipeDerivation.asInstanceOf[SQExpr[PipeDerivation[P]]]
    )
    val result = config match {
      case Some(cfg) => impl.doDeriveConf(cfg.asInstanceOf[impl.Expr[PipeDerivationConfig[P, In, Out]]])
      case None      => impl.doDeriveDef
    }
    result.asInstanceOf[Expr[P[In, Out]]]
  }
}
