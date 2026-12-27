package redef

import org.scalacheck.Prop
import org.typelevel.discipline.Laws

/** Enumerate every endomorphism and Kleisli arrow on the supplied Boolean model. */
private[redef] final class BooleanMonadProperties[M](
    val values: List[M],
    pure: Boolean => M,
    map: (M, Boolean => Boolean) => M,
    bind: (M, Boolean => M) -> M
)(using CanEqual[M, M]) extends Laws:
  private val bits = List(false, true)
  private def tables[A](outputs: List[A]): List[Boolean -> A] =
    for a <- outputs; b <- outputs yield (x: Boolean) => if x then b else a
  val maps = tables(bits)
  val binds = tables(values)

  private val functor = new SimpleRuleSet("functor",
    "map identity" -> Prop(values.forall(m => map(m, identity) == m)),
    "map composition" -> Prop(values.forall: m =>
      maps.forall(f => maps.forall(g => map(map(m, f), g) == map(m, f.andThen(g))))
    )
  )

  val monad = new DefaultRuleSet("monad", Some(functor),
    "left identity" -> Prop(bits.forall(x => binds.forall(f => bind(pure(x), f) == f(x)))),
    "right identity" -> Prop(values.forall(m => bind(m, pure) == m)),
    "associativity" -> Prop(values.forall: m =>
      binds.forall(f => binds.forall(g => bind(bind(m, f), g) == bind(m, x => bind(f(x), g))))
    ),
    "map coherence" -> Prop(values.forall: m =>
      maps.forall(f => map(m, f) == bind(m, f.andThen(pure)))
    )
  )
