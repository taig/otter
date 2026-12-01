package io.taig.otter

import io.taig.data.Data

/** A constraint a value broke, what was found in its place, and what a parser had to say about it.
  *
  * [[io.taig.validation.Violation]] with one more field, and the reason Otter has a failure type of its own. A
  * [[Primitive.Text.Format]] is checked by a parser rather than by a validation, and the parser's error is text that
  * neither the constraint nor the value carries. `message` is that text, and nothing else sets it: whatever a
  * validation reports, its constraint already renders.
  */
final case class Violation(constraint: Constraint, actual: Data, message: Option[String] = None)

object Violation:
  def apply(violation: io.taig.validation.Violation[Constraint]): Violation =
    Violation(violation.constraint, violation.actual)
