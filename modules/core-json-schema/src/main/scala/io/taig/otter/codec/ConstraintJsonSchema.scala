package io.taig.otter.codec

import cats.data.Chain
import cats.syntax.all.*
import io.circe.Json as CirceJson
import io.taig.data.circe.toJson
import io.taig.otter.Constraint
import io.taig.validation.Comparison

/** Translates constraints conservatively. A length counted in UTF-16 code units and an unsupported regex have no
  * faithful keyword here: `minLength` and `maxLength` count code points.
  */
object ConstraintJsonSchema:
  def keywords(constraints: Chain[Constraint]): List[(String, CirceJson)] = constraints.toList.flatMap(keyword)

  def keyword(constraint: Constraint): Option[(String, CirceJson)] = constraint match
    case bound @ Constraint.Primitive.Text.Minimum(_, Constraint.Primitive.Text.Unit.CodePoints) =>
      count("minLength", bound).some
    case bound @ Constraint.Primitive.Text.Maximum(_, Constraint.Primitive.Text.Unit.CodePoints) =>
      count("maxLength", bound).some
    case _: Constraint.Primitive.Text.Minimum         => none
    case _: Constraint.Primitive.Text.Maximum         => none
    case Constraint.Primitive.Text.Matches(reference) =>
      RegexPattern(reference).map(value => "pattern" -> CirceJson.fromString(value))
    case Constraint.Primitive.Number.Minimum(Comparison(reference, true)) =>
      ("exclusiveMinimum" -> reference.toJson).some
    case Constraint.Primitive.Number.Minimum(Comparison(reference, false)) => ("minimum" -> reference.toJson).some
    case Constraint.Primitive.Number.Maximum(Comparison(reference, true))  =>
      ("exclusiveMaximum" -> reference.toJson).some
    case Constraint.Primitive.Number.Maximum(Comparison(reference, false)) => ("maximum" -> reference.toJson).some
    case Constraint.Primitive.Number.Multiple(reference)                   => ("multipleOf" -> reference.toJson).some
    case bound: Constraint.Collection.Minimum                              => count("minItems", bound).some
    case bound: Constraint.Collection.Maximum                              => count("maxItems", bound).some
    case Constraint.Collection.Unique                                      => ("uniqueItems" -> CirceJson.True).some
    case _: Constraint.Collection.Sorted                                   => none
    case bound: Constraint.Object.Minimum                                  => count("minProperties", bound).some
    case bound: Constraint.Object.Maximum                                  => count("maxProperties", bound).some
    case _: Constraint.Generic                                             => none

  /** A bound on a count as the inclusive one admitting the same counts, because a count is an integer.
    *
    * A bound that admits no count at all says so with `not`: no `minItems` or `maxItems` that fits in a `Long` can.
    */
  private def count(name: String, bound: Constraint.Bound[Long]): (String, CirceJson) =
    bound.side.inclusiveReference(bound.comparison).fold("not" -> CirceJson.obj())(name -> CirceJson.fromLong(_))
