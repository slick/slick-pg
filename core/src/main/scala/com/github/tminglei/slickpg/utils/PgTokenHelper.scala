package com.github.tminglei.slickpg.utils

/** Writes the text of (possibly nested) arrays and composites. [[PgTextReader]] reads it. */
object PgTokenHelper {

  sealed trait Token {
    def value: String
  }
  case class GroupToken(members: Seq[Token]) extends Token {
    val value = ""
    override def toString =
      (new StringBuilder)
        .append("GroupToken(")
        .append(members.map(_.toString).mkString(","))
        .append(")")
        .toString
  }

  case object Null extends Token {
    val value = ""
    override def toString = "Null"
  }
  case class  Chunk (value: String) extends Token {
    override def toString = s"Chunk($value)"
  }

  trait Border extends Token
  case class Open (value: String) extends Border {
    override def toString = s"Open($value)"
  }
  case class Close(value: String) extends Border {
    override def toString = s"Close($value)"
  }
  case class Marker(value: String) extends Border {
    override def toString = s"Marker($value)"
  }

  ////////////////////////////////////////////////////////////////////////////

  def isCompatible(open: Token, token: Token): Boolean =
    (open, token) match {
      case (Open("("), Close(")")) => true
      case (Open("["), Close("]")) => true
      case (Open("{"), Close("}")) => true
      case (Open("("), Close("]")) => true  // for range type
      case (Open("["), Close(")")) => true  // for range type
      case (_, _)                  => false
    }


  def createString(root: Token): String = {
    val MARK_REQUIRED_CHAR_LIST = List('\\', '"', ',', '(', ')', '{', '}')

    ///
    def isArray(token: Token): Boolean = token match {
      case GroupToken(mList) =>
        mList match {
          case Open("{") +: _ => true
          case _ => false
        }
      case _ => false
    }

    def isMarkRequired(token: Token, parentIsArray: Boolean): Boolean = token match {
      case _: GroupToken => !parentIsArray || !isArray(token)
      case Chunk(v) => v.isEmpty || v.trim.length < v.length || "NULL".equalsIgnoreCase(v) || v.find(MARK_REQUIRED_CHAR_LIST.contains).isDefined
      case _ => false
    }

    val rootIsArray = isArray(root)
    def appendMark(buf: StringBuilder, level: Int): Unit =
      if (level >= 0) {
        val markLen = math.pow(2, level).toInt
        level match {
          case 0 => buf append "\""
          case 1 => buf append (if (rootIsArray) "\\\"" else "\"\"")
          case 2 => buf append (if (rootIsArray) "\\\"\\\"" else "\\\\\"\"")
          case _ => buf append ("\\" * (markLen -4)) append (if (rootIsArray) "\\\"\\\"" else "\\\\\"\"")
        }
      }

    def appendEscaped(buf: StringBuilder, ch: Char, level: Int): Unit =
      if (level < 0) buf append ch
      else {
        val escapeLen = math.pow(2, level +1).toInt
        ch match {
          case '\\' => buf append ("\\" * escapeLen)
          case '"'  => buf append ("\\" * (escapeLen -1)) append '"'
          case _  =>   buf append ch
        }
      }

    def mergeString(buf: StringBuilder, token: Token, level: Int, parentIsArray: Boolean): Unit = {
      val markRequired = isMarkRequired(token, parentIsArray)
      if (markRequired) appendMark(buf, level)
      token match {
        case GroupToken(mList) => {
          val vList = mList.filterNot(_.isInstanceOf[Marker])
          if (vList.size > 2 && isCompatible(vList.head, vList.last)) {
            buf append vList.head.value
            var isFirst = true
            for (i <- 1 to (vList.length -2)) {
              if (isFirst) isFirst = false else buf append ","
              mergeString(buf, vList(i), level +1, isArray(token))
            }
            buf append vList.last.value
          } else {
            for (t <- vList) {
              t.value.map(appendEscaped(buf, _, level))
            }
          }
        }
        case Chunk(v) => v.map(appendEscaped(buf, _, level))
        case Null if parentIsArray => buf append "null"
        case _  =>  //nothing to do
      }
      if (markRequired) appendMark(buf, level)
    }

    ///
    val buf = new StringBuilder
    mergeString(buf, root, -1, isArray(root))
    buf.toString
  }
}
