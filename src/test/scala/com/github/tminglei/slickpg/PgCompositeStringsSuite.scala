package com.github.tminglei.slickpg

import com.github.tminglei.slickpg.composite.Struct
import org.scalatest.funsuite.AnyFunSuite
import slick.jdbc.{JdbcType, PostgresProfile}

import java.sql.{Connection, DriverManager}
import scala.util.{Failure, Success, Try}

object PgCompositeStringsSuite {
  import utils.TypeConverters._

  case class Text(value: String, n: Int) extends Struct
  case class Texts(items: List[String], n: Int) extends Struct
  case class Optional(value: Option[String], n: Int) extends Struct
  case class Nested(text: Text, n: Int) extends Struct

  trait StringsProfile extends PostgresProfile with PgCompositeSupport with PgArraySupport {
    val textType: JdbcType[Text] = createCompositeJdbcType[Text]("text_c")
    val optionalType: JdbcType[Optional] = createCompositeJdbcType[Optional]("text_c")
    val textArrayType: JdbcType[Seq[Text]] = createCompositeArrayJdbcType[Text]("text_c")
    val textsType: JdbcType[Texts] = createCompositeJdbcType[Texts]("texts_c")
    val nestedType: JdbcType[Nested] = createCompositeJdbcType[Nested]("nested_c")
  }
  object StringsProfile extends StringsProfile
}

/** Checks that strings inside composites survive reading and writing, with Postgres on the other side */
class PgCompositeStringsSuite extends AnyFunSuite with PostgresContainer {
  import PgCompositeStringsSuite._
  import StringsProfile._

  private val special = Seq("\"", "\\", "'", "{", "}", "(", ")", "[", "]", ",", " ", "a")
  private val strings = Seq("", "NULL", "null", "say \"hi\"", "C:\\dir\\", "f(x) [y]", "();", "(,)", "{\"a\": \"b\"}") ++
    special ++ (for (a <- special; b <- special) yield a + b)

  private var conn: Connection = _

  override def afterStart(): Unit = {
    super.afterStart()
    conn = DriverManager.getConnection(container.jdbcUrl)
    val statement = conn.createStatement()
    statement.execute("create type text_c as (value text, n int4)")
    statement.execute("create type texts_c as (items text[], n int4)")
    statement.execute("create type nested_c as (text text_c, n int4)")
  }

  override def beforeStop(): Unit = {
    if (conn != null) conn.close()
    super.beforeStop()
  }

  /**
   * @param build SQL making the value from a string parameter
   * @param field SQL taking the string back out of the value `x`
   */
  private def testStrings[T](name: String, jdbcType: JdbcType[T], pgType: String, build: String, field: String)(value: String => T): Unit = {
    test(s"read strings in $name") {
      val select = conn.prepareStatement(s"select $build")
      checkAll { s =>
        select.setString(1, s)
        val rs = select.executeQuery()
        rs.next()
        (jdbcType.getValue(rs, 1), value(s))
      }
    }

    test(s"write strings in $name") {
      val select = conn.prepareStatement(s"select $field from (select ?::$pgType as x) t")
      checkAll { s =>
        jdbcType.setValue(value(s), select, 1)
        val rs = select.executeQuery()
        rs.next()
        (rs.getString(1), s)
      }
    }
  }

  /** Reports every string for which `run` throws or gives an (actual, expected) pair that differs */
  private def checkAll(run: String => (Any, Any)): Unit = {
    val wrong = strings.map(s => s -> Try(run(s))).collect {
      case (s, Success((actual, expected))) if actual != expected => s"$s became $actual"
      case (s, Failure(e))                                       => s"$s gave $e"
    }
    if (wrong.nonEmpty) fail(wrong.mkString(s"${wrong.size} of ${strings.size} strings:\n", "\n", ""))
  }

  testStrings("a composite", textType, "text_c", "row(?, 7)::text_c", "(x).value")(Text(_, 7))

  testStrings("an optional field of a composite", optionalType, "text_c", "row(?, 7)::text_c", "(x).value")(s => Optional(Some(s), 7))

  testStrings("an array of composites", textArrayType, "text_c[]", "array[row(?, 7)::text_c]", "(x[1]).value")(s => Seq(Text(s, 7)))

  testStrings("an array in a composite", textsType, "texts_c", "row(array[?], 7)::texts_c", "(x).items[1]")(s => Texts(List(s), 7))

  testStrings("a composite in a composite", nestedType, "nested_c", "row(row(?, 1)::text_c, 7)::nested_c", "((x).text).value")(s => Nested(Text(s, 1), 7))

  private def read[T](jdbcType: JdbcType[T], value: String): T = {
    val rs = conn.createStatement().executeQuery(s"select $value")
    rs.next()
    jdbcType.getValue(rs, 1)
  }

  test("read nulls in composites") {
    assert(read(textType, "row(null, 7)::text_c") === Text(null, 7))
    assert(read(optionalType, "row(null, 7)::text_c") === Optional(None, 7))
    assert(read(textsType, "row(null, 7)::texts_c") === Texts(null, 7))
    assert(read(textsType, "row(array[null, 'NULL', ''], 7)::texts_c") === Texts(List(null, "NULL", ""), 7))
    assert(read(nestedType, "row(null, 7)::nested_c") === Nested(null, 7))
    assert(read(textArrayType, "array[null, row('a', 7)::text_c]") === Seq(null, Text("a", 7)))
  }

  test("read arrays with bounds") {
    assert(read(textsType, "row('[0:1]={a,b}'::text[], 7)::texts_c") === Texts(List("a", "b"), 7))
    assert(read(textArrayType, """'[0:0]={"(a,7)"}'::text_c[]""") === Seq(Text("a", 7)))
  }
}
