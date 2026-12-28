package com.github.tminglei.slickpg
package utils

import org.scalatest.funsuite.AnyFunSuite

class PgTokenHelperSuite extends AnyFunSuite {
  import PgTokenHelper._

  test("create string") {
    val input =
      GroupToken(List(
        Open("{"),
        GroupToken(List(
          Marker("\""),
          Open("("),
          Chunk("201"),
          GroupToken(List(
            Marker("\\\""),
            Open("("),
            Chunk("101"),
            GroupToken(List(
              Marker("\\\"\\\""),
              Open("("),
              Chunk("test1'"),
              Marker("\\\"\\\"")
            )),
            GroupToken(List(
              Marker("\\\"\\\""),
              Chunk("2001-01-03 13:21:00"),
              Marker("\\\"\\\"")
            )),
            GroupToken(List(
              Marker("\\\"\\\""),
              Open("["),
              GroupToken(List(
                Marker("\\\"\\\"\\\"\\\""),
                Chunk("2010-01-01 14:30:00"),
                Marker("\\\"\\\"\\\"\\\"")
              )),
              GroupToken(List(
                Marker("\\\"\\\"\\\"\\\""),
                Chunk("2010-01-03 15:30:00"),
                Marker("\\\"\\\"\\\"\\\"")
              )),
              Close(")"),
              Marker("\\\"\\\"")
            )),
            Close(")"),
            Marker("\\\"")
          )),
          Chunk("t"),
          Close(")"),
          Marker("\"")
        )),
        Close("}")
      ))
    val pgStr = createString(input)

    val expected = """{"(201,\"(101,\"\"(test1'\"\",\"\"2001-01-03 13:21:00\"\",\"\"[\\\\\"\"2010-01-01 14:30:00\\\\\"\",\\\\\"\"2010-01-03 15:30:00\\\\\"\")\"\")\",t)"}"""

    assert(pgStr === expected)

    ///
    val input1 =
      GroupToken(List(
        Marker("\""),
        Open("("),
        Chunk("201"),
        GroupToken(List(
          Marker("\\\""),
          Open("("),
          Chunk("101"),
          GroupToken(List(
            Marker("\\\"\\\""),
            Open("("),
            Chunk("test1'"),
            Marker("\\\"\\\"")
          )),
          GroupToken(List(
            Marker("\\\"\\\""),
            Chunk("2001-01-03 13:21:00"),
            Marker("\\\"\\\"")
          )),
          GroupToken(List(
            Marker("\\\"\\\""),
            Open("["),
            GroupToken(List(
              Marker("\\\"\\\"\\\"\\\""),
              Chunk("2010-01-01 14:30:00"),
              Marker("\\\"\\\"\\\"\\\"")
            )),
            GroupToken(List(
              Marker("\\\"\\\"\\\"\\\""),
              Chunk("2010-01-03 15:30:00"),
              Marker("\\\"\\\"\\\"\\\"")
            )),
            Close(")"),
            Marker("\\\"\\\"")
          )),
          Close(")"),
          Marker("\\\"")
        )),
        Chunk("t"),
        Close(")"),
        Marker("\"")
      ))
    val pgStr1 = createString(input1)

    val expected1 = """(201,"(101,""(test1'"",""2001-01-03 13:21:00"",""[\\""2010-01-01 14:30:00\\"",\\""2010-01-03 15:30:00\\"")"")",t)"""
    assert(pgStr1 === expected1)

    ///
    val input2 =
      GroupToken(Open("{") +: List(
        GroupToken(Open("{") +: List(
          Chunk("11"),
          Chunk("12"),
          Chunk("13")
        ) :+ Close("}")),
        GroupToken(Open("{") +: List(
          Chunk("21"),
          Chunk("22"),
          Chunk("23")
        ) :+ Close("}"))
      ) :+ Close("}"))
    val pgStr2 = createString(input2)

    val expected2 = """{{11,12,13},{21,22,23}}"""
    assert(pgStr2 === expected2)

    ///
    val input3 = GroupToken(List(Open("{"), Null, Close("}")))
    val pgStr3 = createString(input3)

    val expected3 = """{null}"""
    assert(pgStr3 === expected3)

    ///
    val input4 = GroupToken(Vector(Open("{"), Null, Close("}")))
    val pgStr4 = createString(input4)

    val expected4 = """{null}"""
    assert(pgStr4 === expected4)
  }
}
