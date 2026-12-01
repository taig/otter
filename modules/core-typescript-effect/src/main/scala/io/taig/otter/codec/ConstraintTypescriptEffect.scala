package io.taig.otter.codec

import cats.data.Chain
import cats.syntax.all.*
import io.taig.data.Data
import io.taig.otter.Constraint
import io.taig.otter.Typescript
import io.taig.otter.TypescriptEffect
import io.taig.validation.Comparison
import io.taig.validation.Side

import java.math.BigDecimal as JBigDecimal
import java.math.BigInteger as JBigInteger

/** Turns the constraints a schema's [[io.taig.validation.Validation]] carries into Effect v4 schema checks.
  *
  * A `Validation` is introspectable: `and` concatenates `constraints`, so what a primitive was built with is still
  * there to be read. Unique and sorted collections and record sizes have no supported translation here; rather than
  * approximate them, those render as nothing. A generated schema that validates less than the server does is safe; one
  * that validates something else is not.
  *
  * A pattern is the one constraint whose counterpart is only sometimes there, because a `java.util.regex` pattern is
  * not a JavaScript one. [[TypescriptRegex]] is what decides, and says nothing where the two would disagree.
  */
object ConstraintTypescriptEffect:
  def filters(constraints: Chain[Constraint]): List[Typescript.Expression] =
    constraints.toList.flatMap(filter)

  def filter(constraint: Constraint): Option[Typescript.Expression] = constraint match
    case bound @ Constraint.Primitive.Text.Minimum(_, unit) => text(bound, unit)
    case bound @ Constraint.Primitive.Text.Maximum(_, unit) => text(bound, unit)
    case Constraint.Primitive.Text.Matches(reference)       =>
      TypescriptRegex(reference).map(TypescriptEffect.filter("isPattern", _))
    case Constraint.Primitive.Number.Minimum(Comparison(reference, true))  => bound("isGreaterThan", reference).some
    case Constraint.Primitive.Number.Minimum(Comparison(reference, false)) =>
      bound("isGreaterThanOrEqualTo", reference).some
    case Constraint.Primitive.Number.Maximum(Comparison(reference, true))  => bound("isLessThan", reference).some
    case Constraint.Primitive.Number.Maximum(Comparison(reference, false)) =>
      bound("isLessThanOrEqualTo", reference).some
    case Constraint.Primitive.Number.Multiple(reference) => bound("isMultipleOf", reference).some
    case bound: Constraint.Collection.Minimum            => count(bound)(length)
    case bound: Constraint.Collection.Maximum            => count(bound)(length)
    case Constraint.Collection.Unique                    => none
    case _: Constraint.Collection.Sorted                 => none
    case _: Constraint.Object                            => none
    case _: Constraint.Generic                           => none

  /** A bound on a count as the inclusive one admitting the same counts, because a count is an integer.
    *
    * A minimum of zero admits every count and says nothing. A bound that admits no count at all rejects everything,
    * because Effect refuses a negative `isMaxLength` and no `isMinLength` that fits in a `Long` would say so.
    */
  private def count(bound: Constraint.Bound[Long])(
      check: (Side, Long) => Typescript.Expression
  ): Option[Typescript.Expression] =
    (bound.side, bound.side.inclusiveReference(bound.comparison)) match
      case (Side.Minimum, Some(0L)) => none
      case (side, Some(reference))  => check(side, reference).some
      case (_, None)                =>
        TypescriptEffect
          .filter("makeFilter", Typescript.Expression.Arrow(Nil, Typescript.Expression.Literal.Boolean(false)))
          .some

  /** JavaScript's `length` counts UTF-16 code units, so only a bound in that Unit is Effect's own length check. One in
    * code points counts what `Array.from` yields, which walks a string by code point.
    */
  private def text(
      bound: Constraint.Bound[Long],
      unit: Constraint.Primitive.Text.Unit
  ): Option[Typescript.Expression] = unit match
    case Constraint.Primitive.Text.Unit.Utf16      => count(bound)(length)
    case Constraint.Primitive.Text.Unit.CodePoints => count(bound)(codePoints)

  private def length(side: Side, reference: Long): Typescript.Expression = side match
    case Side.Minimum => TypescriptEffect.filter("isMinLength", TypescriptEffect.number(JBigDecimal.valueOf(reference)))
    case Side.Maximum => TypescriptEffect.filter("isMaxLength", TypescriptEffect.number(JBigDecimal.valueOf(reference)))

  private def codePoints(side: Side, reference: Long): Typescript.Expression =
    val value = Typescript.Expression.Symbol("value")
    val count = Typescript.Expression.Index(
      Typescript.Expression.Member("Array", Typescript.Expression.Call("from", List(value))),
      Typescript.Expression.Literal.String("length")
    )
    val operator = side match
      case Side.Minimum => Typescript.Expression.Operator.AtLeast
      case Side.Maximum => Typescript.Expression.Operator.AtMost
    TypescriptEffect.filter(
      "makeFilter",
      Typescript.Expression.Arrow(
        List(value),
        Typescript.Expression.Binary(count, operator, TypescriptEffect.number(JBigDecimal.valueOf(reference)))
      )
    )

  private def bound(name: String, reference: Data.Number): Typescript.Expression =
    TypescriptEffect.filter(name, TypescriptEffect.number(decimal(reference)))

  /** The bound as a decimal, taking a binary float through its own `toString` for the reason
    * [[PrimitiveTypescriptExpressionLiteralEncoder]] does: `new BigDecimal(double)` is exact, so a bound of `0.1` would
    * be generated as `Schema.isGreaterThan(0.1000000000000000055511151231257827021181583404541015625)` and reject a
    * value the schema it was read from accepts.
    */
  private def decimal(value: Data.Number): JBigDecimal = value match
    case value: JBigDecimal => value
    case value: JBigInteger => new JBigDecimal(value)
    case value: Long        => new JBigDecimal(value)
    case value: Int         => new JBigDecimal(value)
    case value: Float       => new JBigDecimal(value.toString)
    case value: Double      => JBigDecimal.valueOf(value)
