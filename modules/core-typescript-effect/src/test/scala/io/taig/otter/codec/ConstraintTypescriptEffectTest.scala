package io.taig.otter.codec

import cats.data.Chain
import io.taig.otter.Constraint
import io.taig.validation.Comparison
import io.taig.validation.Direction
import zio.Scope
import zio.test.*

import java.math.BigDecimal as JBigDecimal
import java.math.BigInteger as JBigInteger
import java.util.regex.Pattern

/** What a schema's `Validation` says, said as Effect v4 checks.
  *
  * The module is a table, and a table is worth asserting entry by entry: a filter named wrongly, or a bound moved the
  * wrong way, produces source that still prints and still parses and is simply not the constraint the schema carried.
  * Only the two constraints reachable through a `Json` fixture had ever been exercised, and only from the renderer.
  */
object ConstraintTypescriptEffectTest extends ZIOSpecDefault:
  private def filter(constraint: Constraint): Option[String] =
    ConstraintTypescriptEffect.filter(constraint).map(_.render)

  private val Utf16 = Constraint.Primitive.Text.Unit.Utf16

  private val CodePoints = Constraint.Primitive.Text.Unit.CodePoints

  private def minimum(reference: io.taig.data.Data.Number, exclusive: Boolean): Option[String] =
    filter(Constraint.Primitive.Number.Minimum(Comparison(reference, exclusive)))

  override def spec: Spec[TestEnvironment & Scope, Any] = suite("ConstraintTypescriptEffectTest")(
    suite("text")(
      test("impossible lengths reject even the empty string"):
        assertTrue(
          filter(Constraint.Primitive.Text.Maximum(Comparison.inclusive(-1L), Utf16))
            .contains("Schema.makeFilter(() => false)"),
          filter(Constraint.Primitive.Text.Maximum(Comparison.exclusive(0L), Utf16))
            .contains("Schema.makeFilter(() => false)"),
          filter(Constraint.Primitive.Text.Maximum(Comparison.inclusive(0L), Utf16))
            .contains("Schema.isMaxLength(0)")
        )
      ,
      test("a length is a length"):
        assertTrue(
          filter(Constraint.Primitive.Text.Minimum(Comparison.inclusive(1L), Utf16))
            .contains("Schema.isMinLength(1)"),
          filter(Constraint.Primitive.Text.Maximum(Comparison.inclusive(64L), Utf16))
            .contains("Schema.isMaxLength(64)")
        )
      ,
      /** A length is an integer, so an exclusive bound is the inclusive one next to it -- and the two move in opposite
        * directions, which is the part that is easy to get backwards.
        */
      test("an exclusive bound on a length is the inclusive one next to it"):
        assertTrue(
          filter(Constraint.Primitive.Text.Minimum(Comparison.exclusive(1L), Utf16)).contains("Schema.isMinLength(2)"),
          filter(Constraint.Primitive.Text.Maximum(Comparison.exclusive(9L), Utf16)).contains("Schema.isMaxLength(8)")
        )
      ,
      /** JavaScript's `length` counts UTF-16 code units, so a bound in code points counts what `Array.from` yields. */
      test("a length in code points is counted by code point"):
        assertTrue(
          filter(Constraint.Primitive.Text.Minimum(Comparison.inclusive(2L), CodePoints))
            .contains("""Schema.makeFilter((value) => (Array.from(value)["length"] >= 2))"""),
          filter(Constraint.Primitive.Text.Maximum(Comparison.exclusive(9L), CodePoints))
            .contains("""Schema.makeFilter((value) => (Array.from(value)["length"] <= 8))"""),
          filter(Constraint.Primitive.Text.Minimum(Comparison.inclusive(0L), CodePoints)).isEmpty,
          filter(Constraint.Primitive.Text.Maximum(Comparison.exclusive(0L), CodePoints))
            .contains("Schema.makeFilter(() => false)")
        )
      ,
      test("a pattern both flavours read alike becomes one"):
        assertTrue(
          filter(Constraint.Primitive.Text.Matches(Pattern.compile("^[a-z]+$")))
            .contains("""Schema.isPattern(RegExp("^(?:^[a-z]+$)(?![\\s\\S])", "u"))""")
        )
      ,
      /** The one constraint whose counterpart is only sometimes there. Saying nothing is safe; saying something else is
        * not.
        */
      test("a pattern the two flavours disagree about says nothing"):
        assertTrue(filter(Constraint.Primitive.Text.Matches(Pattern.compile("(?i)^a$"))).isEmpty)
    ),
    suite("number")(
      test("a bound names whether it includes its reference"):
        assertTrue(
          minimum(1L, exclusive = true).contains("Schema.isGreaterThan(1)"),
          minimum(1L, exclusive = false).contains("Schema.isGreaterThanOrEqualTo(1)"),
          filter(Constraint.Primitive.Number.Maximum(Comparison.exclusive(9L)))
            .contains("Schema.isLessThan(9)"),
          filter(Constraint.Primitive.Number.Maximum(Comparison.inclusive(9L)))
            .contains("Schema.isLessThanOrEqualTo(9)")
        )
      ,
      /** Unlike a length, a numeric bound is not moved: a number between 1 and 2 exists, so `greaterThan(1)` is not
        * `greaterThanOrEqualTo(2)`.
        */
      test("an exclusive numeric bound keeps its reference"):
        assertTrue(minimum(1L, exclusive = true).contains("Schema.isGreaterThan(1)"))
      ,
      test("a multiple is a multiple"):
        assertTrue(
          filter(Constraint.Primitive.Number.Multiple(5L)).contains("Schema.isMultipleOf(5)")
        )
      ,
      /** Every branch of the reference's own type, because a bound is written as whatever number the schema carried and
        * each of the six reaches the decimal differently.
        */
      test("every kind of number a bound may carry is spelled as itself"):
        assertTrue(
          minimum(42, exclusive = false).contains("Schema.isGreaterThanOrEqualTo(42)"),
          minimum(42L, exclusive = false).contains("Schema.isGreaterThanOrEqualTo(42)"),
          minimum(new JBigInteger("42"), exclusive = false).contains("Schema.isGreaterThanOrEqualTo(42)"),
          minimum(new JBigDecimal("4.25"), exclusive = false).contains("Schema.isGreaterThanOrEqualTo(4.25)")
        )
      ,
      /** The bug this suite would have caught. `new BigDecimal(double)` is exact, so `0.1` became a bound of
        * `0.1000000000000000055511151231257827021181583404541015625` -- which excludes `0.1` itself, and so rejects a
        * value the schema it was read from accepts.
        */
      test("a binary float bound is spelled the way its own text spells it"):
        assertTrue(
          minimum(0.1d, exclusive = false).contains("Schema.isGreaterThanOrEqualTo(0.1)"),
          minimum(0.1f, exclusive = false).contains(s"Schema.isGreaterThanOrEqualTo(${0.1f.toString})"),
          minimum(2.5d, exclusive = false).contains("Schema.isGreaterThanOrEqualTo(2.5)")
        )
    ),
    suite("collection")(
      test("a size is a size, and an exclusive one is the inclusive one next to it"):
        assertTrue(
          filter(Constraint.Collection.Minimum(Comparison.inclusive(1L))).contains("Schema.isMinLength(1)"),
          filter(Constraint.Collection.Maximum(Comparison.inclusive(9L))).contains("Schema.isMaxLength(9)"),
          filter(Constraint.Collection.Minimum(Comparison.exclusive(1L))).contains("Schema.isMinLength(2)"),
          filter(Constraint.Collection.Maximum(Comparison.exclusive(9L))).contains("Schema.isMaxLength(8)")
        )
      ,
      test("zero and impossible counts do not call Effect constructors with invalid bounds"):
        assertTrue(
          filter(Constraint.Collection.Minimum(Comparison.inclusive(0L))).isEmpty,
          filter(Constraint.Collection.Minimum(Comparison.inclusive(-1L))).isEmpty,
          filter(Constraint.Collection.Maximum(Comparison.inclusive(0L))).contains("Schema.isMaxLength(0)"),
          filter(Constraint.Collection.Maximum(Comparison.exclusive(1L))).contains("Schema.isMaxLength(0)"),
          filter(Constraint.Collection.Maximum(Comparison.exclusive(0L))).contains("Schema.makeFilter(() => false)"),
          filter(Constraint.Collection.Minimum(Comparison.exclusive(Long.MaxValue)))
            .contains("Schema.makeFilter(() => false)")
        )
      ,
      /** These have no supported translation, and approximating one would validate something other than what the schema
        * says. Dropping is the documented answer.
        */
      test("what effect cannot say is dropped rather than approximated"):
        assertTrue(
          filter(Constraint.Collection.Unique).isEmpty,
          filter(Constraint.Collection.Sorted(Direction.Ascending)).isEmpty,
          filter(Constraint.Collection.Sorted(Direction.Descending)).isEmpty
        )
    ),
    /** A record's size is not translated either: effect constrains the fields a struct declares, not how many of them a
      * value carries.
      */
    suite("object")(
      test("the size of a record says nothing"):
        assertTrue(
          filter(Constraint.Object.Minimum(Comparison.inclusive(1L))).isEmpty,
          filter(Constraint.Object.Maximum(Comparison.inclusive(9L))).isEmpty
        )
    ),
    /** A generic constraint is about presence or identity rather than shape, and is enforced by the schema the filter
      * would have been applied to.
      */
    suite("generic")(
      test("a generic constraint says nothing"):
        assertTrue(
          filter(Constraint.Generic.Required).isEmpty,
          filter(Constraint.Generic.Type("uuid")).isEmpty
        )
    ),
    suite("filters")(
      test("a chain of constraints keeps the order it was given and drops what has no counterpart"):
        val constraints = Chain[Constraint](
          Constraint.Primitive.Text.Minimum(Comparison.inclusive(1L), Utf16),
          Constraint.Collection.Unique,
          Constraint.Primitive.Text.Maximum(Comparison.inclusive(9L), Utf16)
        )

        assertTrue(
          ConstraintTypescriptEffect.filters(constraints).map(_.render) ==
            List("Schema.isMinLength(1)", "Schema.isMaxLength(9)")
        )
      ,
      test("no constraints is no filters"):
        assertTrue(ConstraintTypescriptEffect.filters(Chain.empty).isEmpty)
    )
  )
