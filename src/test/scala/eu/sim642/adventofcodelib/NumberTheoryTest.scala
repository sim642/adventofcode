package eu.sim642.adventofcodelib

import NumberTheory._
import org.scalatest.funsuite.AnyFunSuite
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

class NumberTheoryTest extends AnyFunSuite with ScalaCheckPropertyChecks {

  test("triangular") {
    val table = Table(
      ("n", "expected"),
      (1, 1),
      (2, 3),
      (3, 6),
      (4, 10),
      (5, 15),
      (6, 21),
      (7, 28),
      (8, 36),
      (9, 45),
      (10, 55),
    )

    forAll (table) { (n, expected) =>
      assert(triangular(n) == expected)
    }
  }

  test("triangularRoot") {
    val table = Table(
      ("n", "expected"),
      (1, 1),
      (2, 1),

      (3, 2),
      (4, 2),
      (5, 2),

      (6, 3),
      (7, 3),
      (8, 3),
      (9, 3),

      (10, 4),
      (11, 4),
      (12, 4),
      (13, 4),
      (14, 4),

      (15, 5),
      (21, 6),
      (28, 7),
      (36, 8),
      (45, 9),
      (55, 10),
    )

    forAll (table) { (n, expected) =>
      assert(triangularRoot(n) == expected)
    }
  }
}
