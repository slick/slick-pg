package com.github.tminglei.slickpg
package utils

import java.sql.ResultSet
import java.util.{Map => JMap}

import scala.reflect.ClassTag

object SimpleArrayUtils {
  import PgTokenHelper._

  /**
   * Parses the text form of a Postgres array. An unquoted `NULL` element becomes null; a nested array is
   * passed to `convert` as its unparsed text. Returns None if `arrString` is null.
   */
  def fromString[T](convert: String => T)(arrString: String): Option[Seq[T]] =
    Option(arrString).map(new ArrayTextParser(_).parse().map {
      case Some(element) => convert(element)
      case None          => null.asInstanceOf[T]
    })

  /** In array text only `{`, `}`, `,`, `"` and `\` are special, and `\` makes the next character literal. */
  private class ArrayTextParser(text: String) {
    private var pos = 0

    /** The top-level elements, with None for NULL */
    def parse(): Seq[Option[String]] = {
      val elements = Vector.newBuilder[Option[String]]
      expect('{')
      if (peek == '}') pos += 1
      else {
        var more = true
        while (more) {
          elements += element()
          more = peek == ','
          if (more) pos += 1 else expect('}')
        }
      }
      if (pos < text.length) fail("unexpected text after the array")
      elements.result()
    }

    private def element(): Option[String] = peek match {
      case '"' => Some(quoted())
      case '{' => Some(nested())
      case _   => unquoted()
    }

    private def quoted(): String = {
      val buf = new StringBuilder
      expect('"')
      while (peek != '"') buf append nextChar()
      pos += 1
      buf.toString
    }

    private def unquoted(): Option[String] = {
      val start = pos
      val buf = new StringBuilder
      while (peek != ',' && peek != '}') {
        if (peek == '"' || peek == '{') fail(s"unexpected '$peek'")
        buf append nextChar()
      }
      if (pos == start) fail("missing element")
      if (text.substring(start, pos).equalsIgnoreCase("NULL")) None else Some(buf.toString)
    }

    private def nested(): String = {
      val start = pos
      expect('{')
      var depth = 1
      while (depth > 0) peek match {
        case '"' => quoted()
        case '{' => depth += 1; pos += 1
        case '}' => depth -= 1; pos += 1
        case _   => nextChar()
      }
      text.substring(start, pos)
    }

    private def peek: Char =
      if (pos < text.length) text.charAt(pos) else fail("unexpected end")

    /** Consumes one possibly escaped character */
    private def nextChar(): Char = {
      if (peek == '\\') pos += 1
      val ch = peek
      pos += 1
      ch
    }

    private def expect(ch: Char): Unit =
      if (peek == ch) pos += 1 else fail(s"expected '$ch'")

    private def fail(message: String): Nothing =
      throw new IllegalArgumentException(s"Malformed array text, $message at position $pos: $text")
  }

  private def escaped(str: String): String = {
    val buf = new StringBuilder()
    str.map {
      case '\'' => buf append "''"
      case ch   => buf append ch
    }
    buf.toString
  }

  private def mkStringInternal[T](toString: T => String, escape: String => String)(value: Seq[Any]): String = {
    def toGroupToken(vList: Seq[Any]): Token = GroupToken(Open("{") +: vList.map {
      case null | None => Null
      case v if v.isInstanceOf[Seq[_]] => toGroupToken(v.asInstanceOf[Seq[_]])
      case v    => Chunk(escape(toString(v.asInstanceOf[T])))
    } :+ Close("}"))

    createString (value match {
      case null  => Null
      case vList => toGroupToken(vList)
    })
  }

  def mkString[T](toString: T => String)(value: Seq[Any]): String = mkStringInternal[T](toString, escaped)(value)
  def mkStringUnsafe[T](toString: T => String)(value: Seq[Any]): String = mkStringInternal[T](toString, identity)(value)

  def mkArray[T : ClassTag](mkString: (Seq[T] => String))(sqlBaseType: String, vList: Seq[T]): java.sql.Array =
    new SimpleArray(sqlBaseType, vList, mkString)

  ////////////////////////////////////////////////////////////////////////////////////

  /** !!! NOTE: only used to transfer array data into driver/preparedStatement. !!! */
  private class SimpleArray[T : ClassTag](sqlBaseTypeName: String, vList: Seq[T], mkString: (Seq[T] => String)) extends java.sql.Array {

    override def getBaseTypeName = sqlBaseTypeName.replace("[]", "").trim

    override def getBaseType(): Int = ???

    override def getArray(): AnyRef = vList.toArray

    override def getArray(map: JMap[String, Class[_]]): AnyRef = ???

    override def getArray(index: Long, count: Int): AnyRef = ???

    override def getArray(index: Long, count: Int, map: JMap[String, Class[_]]): AnyRef = ???

    override def getResultSet(): ResultSet = ???

    override def getResultSet(map: JMap[String, Class[_]]): ResultSet = ???

    override def getResultSet(index: Long, count: Int): ResultSet = ???

    override def getResultSet(index: Long, count: Int, map: JMap[String, Class[_]]): ResultSet = ???

    override def free() = { /* nothing to do */ }

    override def toString = mkString(vList)
  }
}
