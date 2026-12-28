package com.github.tminglei.slickpg.utils

import org.scalatest.funsuite.AnyFunSuite

class SimpleArrayUtilsSuite extends AnyFunSuite {

  test("fromString") {
    val v1 = SimpleArrayUtils.fromString(identity)("""{)}""")
    assert(v1 === Some(Seq(")")))

    val v2 = SimpleArrayUtils.fromString(identity)("""{"prefix)"}""")
    assert(v2 === Some(Seq("prefix)")))

    val v3 = SimpleArrayUtils.fromString(identity)("""{")"}""")
    assert(v3 === Some(Seq(")")))

    val v4 = SimpleArrayUtils.fromString(identity)("""{"other",")"}""")
    assert(v4 === Some(Seq("other", ")")))

    val v5 = SimpleArrayUtils.fromString(identity)("""{")suffix"}""")
    assert(v5 === Some(Seq(")suffix")))
  }

  // Each key is how Postgres prints a one-element text[] holding the value, e.g. SELECT ARRAY['(']::text
  Seq(
    """{"\""}"""     -> "\"",
    """{"\\"}"""     -> "\\",
    """{"\\\""}"""   -> "\\\"",
    """{"\"\""}"""   -> "\"\"",
    """{"{\""}"""    -> "{\"",
    """{"{\"}"}"""   -> "{\"}",
    """{(}"""        -> "(",
    """{[a}"""       -> "[a"
  ).foreach { case (arrayText, element) =>
    test(s"fromString reads $arrayText") {
      assert(SimpleArrayUtils.fromString(identity)(arrayText) === Some(Seq(element)))
    }
  }

  test("mkString & fromString") {
    val input = List("Test \\n")
    val str = SimpleArrayUtils.mkString[String](identity)(input)
    val result = SimpleArrayUtils.fromString[String](identity)(str).orNull
    assert(result == input)
  }

  private def parse(arrayText: String) = SimpleArrayUtils.fromString(identity)(arrayText)

  test("fromString with empty arrays, empty strings and nulls") {
    assert(parse("{}") === Some(Nil))
    assert(parse("""{""}""") === Some(Seq("")))
    assert(parse("""{NULL,"NULL",null}""") === Some(Seq(null, "NULL", null)))
    assert(parse(null) === None)
  }

  test("fromString with several elements") {
    assert(parse("""{a,"b,c","{d}","say \"hi\"",(e),"\\",f g}""") ===
      Some(Seq("a", "b,c", "{d}", "say \"hi\"", "(e)", "\\", "f g")))
    assert(parse("""{"[1,3)","(,5]"}""") === Some(Seq("[1,3)", "(,5]")))
    assert(parse("""{"{\"a\": [1, \"x\\\"y\"]}"}""") === Some(Seq("""{"a": [1, "x\"y"]}""")))
  }

  test("fromString passes nested arrays on as array text") {
    val nested = parse("""{{"a,}",b},{"\"",NULL}}""")
    assert(nested === Some(Seq("""{"a,}",b}""", """{"\"",NULL}""")))
    assert(nested.get.map(parse(_).get) === Seq(Seq("a,}", "b"), Seq("\"", null)))
  }

  test("fromString rejects malformed text") {
    Seq("", "a", "{", "{a", "{a,}", "{,a}", "{\"a}", "{a}b", "{{a}", "{a\\").foreach { arrayText =>
      withClue(arrayText) {
        assertThrows[IllegalArgumentException](parse(arrayText))
      }
    }
  }
}
