package com.github.tminglei.slickpg

import scala.reflect.{ClassTag, classTag}
import composite.Struct
import slick.jdbc.{PositionedResult, PostgresProfile}
import slick.jdbc.SetParameter

import scala.compiletime.{error, erasedValue, summonInline, summonFrom}
import utils.PgTextReader._
import utils.PgTokenHelper._
import utils.TypeConverters._
import utils.RegisteredTypeConverter

/**
 * @param fromText reads what Postgres printed for the value, or None for NULL
 * @param isEmpty  whether the value is NULL, a composite with only empty fields, or an array with no elements but empty composites or arrays
 */
case class TokenConverter[T](fromText: Option[String] => T, toToken: T => Token, isEmpty: Option[String] => Boolean = _.isEmpty)


trait PgCompositeSupport extends utils.PgCommonJdbcTypes with array.PgArrayJdbcTypes { driver: PostgresProfile =>

  protected lazy val emptyMembersAsNull = true

  inline implicit def baseConverter[T](using fromString: RegisteredTypeConverter[String, T], toStringFn: RegisteredTypeConverter[T, String]): TokenConverter[T] = new TokenConverter[T](
    _.map(fromString.convert).getOrElse(null.asInstanceOf[T]),
    value => if (value == null) Null else Chunk(toStringFn.convert(value)))

  //---
  inline def createCompositeJdbcType[T <: Struct: ClassTag](sqlTypeName: String, cl: ClassLoader = getClass.getClassLoader): GenericJdbcType[T] = {
    lazy val util = new PgCompositeSupportUtils(cl, emptyMembersAsNull)
    new GenericJdbcType[T](sqlTypeName, util.mkCompositeFromString[T], util.mkStringFromComposite[T])
  }

  inline def createCompositeArrayJdbcType[T <: Struct: ClassTag](sqlTypeName: String, cl: ClassLoader = getClass.getClassLoader): AdvancedArrayJdbcType[T] = {
    lazy val util = new PgCompositeSupportUtils(cl, emptyMembersAsNull)
    new AdvancedArrayJdbcType[T](sqlTypeName, util.mkCompositeSeqFromString[T], util.mkStringFromCompositeSeq[T])
  }

  /// Plain SQL support
  inline def nextComposite[T <: Struct: ClassTag](r: PositionedResult, cl: ClassLoader = getClass.getClassLoader): Option[T] = {
    val util = new PgCompositeSupportUtils(cl, emptyMembersAsNull)
    r.nextStringOption().map(util.mkCompositeFromString[T])
  }

  inline def nextCompositeArray[T <: Struct: ClassTag](r: PositionedResult, cl: ClassLoader = getClass.getClassLoader): Option[Seq[T]] = {
    val util = new PgCompositeSupportUtils(cl, emptyMembersAsNull)
    r.nextStringOption().map(util.mkCompositeSeqFromString[T])
  }

  inline def createCompositeSetParameter[T <: Struct: ClassTag](sqlTypeName: String, cl: ClassLoader = getClass.getClassLoader): SetParameter[T] = {
    val util = new PgCompositeSupportUtils(cl, emptyMembersAsNull)
    utils.PlainSQLUtils.mkSetParameter[T](sqlTypeName, util.mkStringFromComposite[T])
  }

  inline def createCompositeOptionSetParameter[T <: Struct: ClassTag](sqlTypeName: String, cl: ClassLoader = getClass.getClassLoader): SetParameter[Option[T]] = {
    val util = new PgCompositeSupportUtils(cl, emptyMembersAsNull)
    utils.PlainSQLUtils.mkOptionSetParameter[T](sqlTypeName, util.mkStringFromComposite[T])
  }

  inline def createCompositeArraySetParameter[T <: Struct: ClassTag](sqlTypeName: String, cl: ClassLoader = getClass.getClassLoader): SetParameter[Seq[T]]  = {
    val util = new PgCompositeSupportUtils(cl, emptyMembersAsNull)
    utils.PlainSQLUtils.mkArraySetParameter[T](sqlTypeName, seqToStr = Some(util.mkStringFromCompositeSeq[T]))
  }

  inline def createCompositeOptionArraySetParameter[T <: Struct: ClassTag](sqlTypeName: String, cl: ClassLoader = getClass.getClassLoader): SetParameter[Option[Seq[T]]] = {
    val util = new PgCompositeSupportUtils(cl, emptyMembersAsNull)
    utils.PlainSQLUtils.mkArrayOptionSetParameter[T](sqlTypeName, seqToStr = Some(util.mkStringFromCompositeSeq[T]))
  }
}

class PgCompositeSupportUtils(cl: ClassLoader, emptyMembersAsNull: Boolean) {
  import scala.deriving.*
  import scala.compiletime.{error, erasedValue, summonInline}

  inline def mkCompositeFromString[T] = {
    val c = deriveOrSummon[T]
    (input: String) => c.fromText(Some(input))
  }

  inline def mkStringFromComposite[T] = {
    val c = deriveOrSummon[T]
    (value: T) => createString(c.toToken(value))
  }

  inline def mkCompositeSeqFromString[T] = {
    val c: TokenConverter[Seq[T]] = deriveOrSummon[Seq[T]]
    (input: String) => c.fromText(Some(input))
  }

  inline def mkStringFromCompositeSeq[T] = {
    val c: TokenConverter[Seq[T]] = deriveOrSummon[Seq[T]]
    (value: Seq[T]) => createString(c.toToken(value))
  }

  def seqConverter[T](delegate: TokenConverter[T], nullable: Boolean): TokenConverter[Seq[T]] = TokenConverter[Seq[T]](
    _.map { t =>
      val elements = readArray(t)
      if (!nullable && elements.contains(None))
        throw new IllegalArgumentException(s"NULL in an array of primitives, use Option for its elements: $t")
      elements.map(delegate.fromText)
    }.orNull,
    {
      case vList: Seq[Any] => {
        val members = Open("{") +: vList.map(delegate.toToken) :+ Close("}")
        GroupToken(members)
      }
      case null => Null
      case value => throw new IllegalArgumentException("WRONG type value: " + value)
    },
    _.forall(readArray(_).forall(element => element.isDefined && delegate.isEmpty(element))))

  def optConverter[T](delegate: TokenConverter[T]): TokenConverter[Option[T]] = new TokenConverter[Option[T]](
    text => if (text.isEmpty || emptyMembersAsNull && delegate.isEmpty(text)) None else Some(delegate.fromText(text)),
    {
      case Some(v: T) => delegate.toToken(v)
      case None => Null
      case value => throw new IllegalArgumentException("WRONG type value: " + value)
    },
    delegate.isEmpty)

  inline def summonInstances[Elems <: Tuple]: List[TokenConverter[?]] = {
    inline erasedValue[Elems] match {
      case _: (elem *: elems) => deriveOrSummon[elem] :: summonInstances[elems]
      case _: EmptyTuple => Nil
    }
  }

  inline def deriveOrSummon[Elem]: TokenConverter[Elem] = summonFrom {
      case m: Mirror.Of[Elem & Struct] =>
        summonFrom { case ct: ClassTag[Elem & Struct] => derived[Elem & Struct].asInstanceOf[TokenConverter[Elem]] }
      case _: (Elem <:< Option[Any]) =>
        inline erasedValue[Elem] match {
          case _: Option[t] =>
            val elemConverter: TokenConverter[t] = deriveOrSummon[t]
            optConverter(elemConverter).asInstanceOf[TokenConverter[Elem]]
        }
      case _: (Elem <:< Seq[Any]) =>
        inline erasedValue[Elem] match {
          case _: Seq[t] =>
            val elemConverter: TokenConverter[t] = deriveOrSummon[t]
            val nullable = summonFrom { case _: (`t` <:< AnyVal) => false; case _ => true }
            seqConverter(elemConverter, nullable).asInstanceOf[TokenConverter[Elem]]
        }
      case _ => summonInline[TokenConverter[Elem]]
  }

  def convertProduct[T <: Struct: ClassTag](p: Mirror.ProductOf[T], elems: => List[TokenConverter[?]]): TokenConverter[T] =
    new TokenConverter[T](
        _.map { t =>
          val args = readComposite(t).zip(elems).map { case (field, converter) => converter.fromText(field) }

          classTag.runtimeClass.getConstructors.head.newInstance(args:_*).asInstanceOf[T]
        }.getOrElse(null.asInstanceOf[T]), value =>
        if (value == null) Null
        else {
          val tokens = value.asInstanceOf[Product].productIterator.zip(elems).toSeq.map({
            case (v, converter) => converter.asInstanceOf[TokenConverter[Any]].toToken(v)
          })
          val members = Open("(") +: tokens :+ Close(")")
          GroupToken(members)
        },
        _.forall { t =>
          val (fields, unmapped) = readComposite(t).splitAt(elems.size)
          fields.zip(elems).forall { case (field, converter) => converter.isEmpty(field) } && unmapped.forall(_.isEmpty)
        })

  inline def derived[T <: Struct: ClassTag](using m: Mirror.Of[T]): TokenConverter[T] = {
    lazy val elemInstances = summonInstances[m.MirroredElemTypes]
    inline m match
      case p: Mirror.ProductOf[T] => convertProduct[T](p, elemInstances)
  }

}
