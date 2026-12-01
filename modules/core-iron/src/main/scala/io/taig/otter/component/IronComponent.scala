package io.taig.otter.component

import cats.data.Chain
import io.github.iltotore.iron.*
import io.taig.otter.Constraint
import io.taig.otter.Reference
import io.taig.otter.operation.CollectionOperation
import io.taig.otter.operation.PrimitiveOperation
import io.taig.validation.Validation

/** The iron vocabulary: a schema whose type carries the constraint its validation checks.
  *
  * Each member builds the very node its plain counterpart in [[PrimitiveComponent]] and [[CollectionComponent]] builds,
  * out of the validation `io.taig.validation.iron` derives from the demanded constraint, and hands it back refined. Mix
  * it in next to a format's own vocabulary, in a namespace of its own so that the refined and the unrefined member of a
  * name never meet in overload resolution:
  *
  * ```scala
  * object json extends JsonComponent:
  *   object refined
  *       extends IronComponent.Number[Json.Primitive.Number.Schema],
  *         IronComponent.Text[Json.Primitive.Text.Schema],
  *         IronComponent.Collection[Json.Node, Json.Collection.Schema]
  *
  * json.field("title", json.refined.string[MinLength[1] & MaxLength[64]])
  * json.field("pages", json.refined.int[Greater[0]])
  * json.field("tags", json.refined.list[MaxLength[10]](json.string))
  * ```
  *
  * The refinement is a cast, and it is the only thing these members add. The write side never needed one: `B :| A` is a
  * subtype of `B`, which a contravariant slot already accepts. The read side is the claim, and it holds because the
  * validation the node carries is the derivation of `A` itself, so a value that fails `A` never leaves a decoder. Iron
  * erases `B :| A` to `B`, so there is no coercion left to perform at runtime.
  *
  * Every member is `inline`, because the derivation is: it reads the constraint at the call site, so a member generic
  * in `A` can only hand it on by being expanded there too. A constraint the derivation cannot express is a compile
  * error where the member is called.
  */
object IronComponent:
  /** Only the carriers with a `Numeric` are here, because the derivation asks for one: an `Int` literal such as the `0`
    * in `Positive` is converted to the carrier through it. `java.math.BigDecimal` and `BigInteger` have none, so those
    * take a hand written validation through [[PrimitiveComponent.Number]] instead.
    */
  trait Number[F[-_, +_]](using F: PrimitiveOperation.Number[F]):
    @SuppressWarnings(Array("scalafix:DisableSyntax.asInstanceOf"))
    inline def double[A]: F[Double :| A, Double :| A] =
      F.double(io.taig.validation.iron.number[Double].apply[A]).asInstanceOf[F[Double :| A, Double :| A]]

    @SuppressWarnings(Array("scalafix:DisableSyntax.asInstanceOf"))
    inline def float[A]: F[Float :| A, Float :| A] =
      F.float(io.taig.validation.iron.number[Float].apply[A]).asInstanceOf[F[Float :| A, Float :| A]]

    @SuppressWarnings(Array("scalafix:DisableSyntax.asInstanceOf"))
    inline def int[A]: F[Int :| A, Int :| A] =
      F.int(io.taig.validation.iron.number[Int].apply[A]).asInstanceOf[F[Int :| A, Int :| A]]

    @SuppressWarnings(Array("scalafix:DisableSyntax.asInstanceOf"))
    inline def long[A]: F[Long :| A, Long :| A] =
      F.long(io.taig.validation.iron.number[Long].apply[A]).asInstanceOf[F[Long :| A, Long :| A]]

  /** [[text]] takes the constructor rather than naming the carrier, so a text carried as something other than a
    * `String` -- a `CIString`, a wrapper of your own -- refines without this module having to know the type. Anything
    * of the shape `Validation => F[B, B]` fits, [[string]] being that constructor at `String`:
    *
    * ```scala
    * json.refined.text[Match[Email.Pattern] & MaxLength[64]](json.ciString)
    * ```
    *
    * The derivation asks the carrier for a `Count`, and a pattern constraint asks it for a `Matches` and an `Encoder`.
    * `io.taig.validation.cistring` carries all three for `CIString`.
    */
  trait Text[F[-_, +_]](using F: PrimitiveOperation.Text[F]):
    final class text[A]:
      @SuppressWarnings(Array("scalafix:DisableSyntax.asInstanceOf"))
      inline def apply[B](schema: Validation[Constraint.Primitive.Text, B] => F[B, B]): F[B :| A, B :| A] =
        schema(io.taig.validation.iron.text[B].apply[A]).asInstanceOf[F[B :| A, B :| A]]

    object text:
      def apply[A]: text[A] = new text[A]

    inline def string[A]: F[String :| A, String :| A] = text[A](F.string)

  /** Each member is applied twice, because the constraint is given where the element schema is inferred and Scala has
    * no partial type application: `list[MaxLength[10]](json.string)` is `list.apply[MaxLength[10]].apply(json.string)`.
    */
  trait Collection[Bound[-_, +_], F[_[-w, +r] <: Bound[w, r], -_, +_]]:
    final class chain[A]:
      @SuppressWarnings(Array("scalafix:DisableSyntax.asInstanceOf"))
      inline def apply[S[-w, +r] <: Bound[w, r], W, R](schema: => S[W, R])(using
          F: CollectionOperation[F[S, *, *], S]
      ): F[S, Chain[W] :| A, Chain[R] :| A] =
        val validation = io.taig.validation.iron.collection[Chain[R]].apply[A]
        F.chained(Reference.later(schema), validation).asInstanceOf[F[S, Chain[W] :| A, Chain[R] :| A]]

    object chain:
      def apply[A]: chain[A] = new chain[A]

    final class vector[A]:
      @SuppressWarnings(Array("scalafix:DisableSyntax.asInstanceOf"))
      inline def apply[S[-w, +r] <: Bound[w, r], W, R](schema: => S[W, R])(using
          F: CollectionOperation[F[S, *, *], S]
      ): F[S, Vector[W] :| A, Vector[R] :| A] =
        val validation = io.taig.validation.iron.collection[Vector[R]].apply[A]
        F.indexed(Reference.later(schema), validation).asInstanceOf[F[S, Vector[W] :| A, Vector[R] :| A]]

    object vector:
      def apply[A]: vector[A] = new vector[A]

    final class list[A]:
      @SuppressWarnings(Array("scalafix:DisableSyntax.asInstanceOf"))
      inline def apply[S[-w, +r] <: Bound[w, r], W, R](schema: => S[W, R])(using
          F: CollectionOperation[F[S, *, *], S]
      ): F[S, List[W] :| A, List[R] :| A] =
        val validation = io.taig.validation.iron.collection[List[R]].apply[A]
        F.linked(Reference.later(schema), validation).asInstanceOf[F[S, List[W] :| A, List[R] :| A]]

    object list:
      def apply[A]: list[A] = new list[A]

  /** Widens the write side back to the carrier the refinement sits on, so that a value the read side must reject can be
    * written at all.
    *
    * The read side keeps its claim, so the result reads a refined value and writes an unrefined one. That is what a
    * test of a constraint needs: it submits the carrier, and the decoder is the thing under test.
    *
    * Sound for the same reason the refinement above it is. Iron erases `B :| A` to `B`, so the node this widens was
    * built at `B` in the first place; no encoder reads the [[io.taig.validation.Validation]] a node carries, so nothing
    * that was going to check the constraint is bypassed; and the cast leaves the node alone rather than wrapping it in
    * a `Modify`, which is the property [[IronComponent]]'s own tests pin.
    *
    * It says nothing about a write side that was mapped through a function assuming the refinement. Widen before
    * composing, not after.
    */
  trait Unrefined:
    extension [F[-_, +_], B, A, R](fa: F[B :| A, R])
      @SuppressWarnings(Array("scalafix:DisableSyntax.asInstanceOf"))
      def unrefined: F[B, R] = fa.asInstanceOf[F[B, R]]
