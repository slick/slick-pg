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
    Option(arrString).map(PgTextReader.readArray(_).map {
      case Some(element) => convert(element)
      case None          => null.asInstanceOf[T]
    })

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
