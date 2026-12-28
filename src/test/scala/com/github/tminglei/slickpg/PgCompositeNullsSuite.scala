package com.github.tminglei.slickpg

import com.github.tminglei.slickpg.composite.Struct
import org.scalatest.funsuite.AnyFunSuite

object PgCompositeNullsSuite {
  case class Child(value: Option[String]) extends Struct
  case class Parent(child: Option[Child]) extends Struct
  case class Grandparent(parent: Option[Parent]) extends Struct
  case class Strings(items: Option[List[String]]) extends Struct
  case class Children(items: Option[List[Child]]) extends Struct
  case class Ints(items: List[Int]) extends Struct
  case class OptionalInts(items: List[Option[Int]]) extends Struct
}

/** Checks how NULLs in composites are read, with and without emptyMembersAsNull */
class PgCompositeNullsSuite extends AnyFunSuite {
  import PgCompositeNullsSuite._
  import PgCompositeStringsSuite.StringsProfile._
  import utils.TypeConverters._

  private val emptyAsNull = new PgCompositeSupportUtils(getClass.getClassLoader, emptyMembersAsNull = true)
  private val emptyKept = new PgCompositeSupportUtils(getClass.getClassLoader, emptyMembersAsNull = false)

  test("optional composite") {
    val readAsNull = emptyAsNull.mkCompositeFromString[Parent]
    val readKept = emptyKept.mkCompositeFromString[Parent]
    assert(readAsNull("()") === Parent(None))
    assert(readKept("()") === Parent(None))
    assert(readAsNull("""("()")""") === Parent(None))
    assert(readKept("""("()")""") === Parent(Some(Child(None))))
    assert(readAsNull("(\"(\"\"\"\")\")") === Parent(Some(Child(Some("")))))
  }

  test("optional composite in an optional composite") {
    val text = """("(""()"")")"""
    assert(emptyAsNull.mkCompositeFromString[Grandparent].apply(text) === Grandparent(None))
    assert(emptyKept.mkCompositeFromString[Grandparent].apply(text) === Grandparent(Some(Parent(Some(Child(None))))))
  }

  test("optional array") {
    val readAsNull = emptyAsNull.mkCompositeFromString[Strings]
    val readKept = emptyKept.mkCompositeFromString[Strings]
    assert(readAsNull("({})") === Strings(None))
    assert(readKept("({})") === Strings(Some(Nil)))
    assert(readAsNull("""("{NULL,NULL}")""") === Strings(Some(List(null, null))))
    assert(readKept("""("{NULL,NULL}")""") === Strings(Some(List(null, null))))
  }

  test("optional array of composites") {
    assert(emptyAsNull.mkCompositeFromString[Children].apply("""("{()}")""") === Children(None))
    assert(emptyKept.mkCompositeFromString[Children].apply("""("{()}")""") === Children(Some(List(Child(None)))))
    assert(emptyAsNull.mkCompositeFromString[Children].apply("({NULL})") === Children(Some(List(null))))
  }

  test("fields missing from the case class are not empty") {
    val read = emptyAsNull.mkCompositeFromString[Parent]
    assert(read("""("(,b)")""") === Parent(Some(Child(None))))
    assert(read("""("(,)")""") === Parent(None))
  }

  test("array of primitives") {
    val error = intercept[IllegalArgumentException](emptyAsNull.mkCompositeFromString[Ints].apply("""("{1,NULL}")"""))
    assert(error.getMessage.contains("{1,NULL}"))
    assert(emptyAsNull.mkCompositeFromString[Ints].apply("""("{1,2}")""") === Ints(List(1, 2)))
    assert(emptyAsNull.mkCompositeFromString[OptionalInts].apply("""("{1,NULL}")""") === OptionalInts(List(Some(1), None)))
  }
}
