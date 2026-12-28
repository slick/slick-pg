package com.github.tminglei.slickpg.utils

import org.scalatest.funsuite.AnyFunSuite

/** Round trips through Postgres are covered by PgCompositeStringsSuite */
class PgTextReaderSuite extends AnyFunSuite {
  import PgTextReader._

  test("read composite fields") {
    assert(readComposite("""(1,a b,"c,d","e ""f"" \\ (g)")""") === Seq(Some("1"), Some("a b"), Some("c,d"), Some("""e "f" \ (g)""")))
  }

  test("read nulls, empty strings and the string NULL in a composite") {
    assert(readComposite("""(,"",NULL,)""") === Seq(None, Some(""), Some("NULL"), None))
    assert(readComposite("()") === Seq(None))
  }

  test("read nested composites and arrays one level at a time") {
    val array = """{"(201,\"(101,\"\"(test1'\"\",\"\"[2010-01-01,2010-01-03)\"\")\",t)"}"""
    val outer = readArray(array).head.get
    assert(outer === """(201,"(101,""(test1'"",""[2010-01-01,2010-01-03)"")",t)""")
    val inner = readComposite(outer)(1).get
    assert(inner === """(101,"(test1'","[2010-01-01,2010-01-03)")""")
    assert(readComposite(inner) === Seq(Some("101"), Some("(test1'"), Some("[2010-01-01,2010-01-03)")))
    assert(readComposite("""("{a,""b c""}",1)""").head.map(readArray) === Some(Seq(Some("a"), Some("b c"))))
  }

  test("skip the bounds of an array") {
    assert(readArray("[0:1]={a,b}") === Seq(Some("a"), Some("b")))
    assert(readArray("[-1:0][2:2]={{a},{b}}") === Seq(Some("{a}"), Some("{b}")))
  }

  test("reject malformed arrays") {
    Seq("", "a", "{", "{a", "{a,", "{a,}", "{,a}", "{a}b", "{\"a}", "{{a}", "[0:1]", "[0:1]=", "[0:1]=a").foreach { text =>
      withClue(text) {
        assertThrows[IllegalArgumentException](readArray(text))
      }
    }
  }

  test("reject malformed composites") {
    Seq("", "a", "(", "(a", "(a,", "(a)b", "(\"a)", "((a))", "{a}").foreach { text =>
      withClue(text) {
        assertThrows[IllegalArgumentException](readComposite(text))
      }
    }
  }
}
