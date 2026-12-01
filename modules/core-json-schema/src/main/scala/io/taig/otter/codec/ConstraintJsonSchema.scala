package io.taig.otter.codec

import cats.data.Chain
import cats.syntax.all.*
import io.circe.Json as CirceJson
import io.taig.data.circe.toJson
import io.taig.otter.Constraint
import io.taig.validation.Comparison
import io.taig.validation.Side

/** Translates constraints conservatively. UTF-16 lengths and unsupported regexes have no faithful keyword here. */
object ConstraintJsonSchema:
  def keywords(constraints: Chain[Constraint]): List[(String, CirceJson)] = constraints.toList.flatMap(keyword)

  def keyword(constraint: Constraint): Option[(String, CirceJson)] = constraint match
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

  /** An exclusive bound on a count is the inclusive one next to it, because a count is an integer.
    *
    * Where there is none in a `Long`, or a maximum would be negative, the bound admits no count at all. A maximum says
    * so with `not`, since a negative `maxItems` is not a valid keyword; a minimum says so with the count one past
    * `Long.MaxValue`, which is.
    */
  private def count(name: String, bound: Constraint.Bound[Long]): (String, CirceJson) =
    (bound.side, bound.side.inclusive(bound.comparison)) match
      case (Side.Minimum, Some(reference))                   => name -> CirceJson.fromLong(reference.max(0L))
      case (Side.Minimum, None)                              => name -> CirceJson.fromBigInt(BigInt(Long.MaxValue) + 1)
      case (Side.Maximum, Some(reference)) if reference >= 0 => name -> CirceJson.fromLong(reference)
      case (Side.Maximum, _)                                 => "not" -> CirceJson.obj()
