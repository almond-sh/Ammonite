package ammonite.debugger

/**
 * Accessors of the fields of JSON objects, like the DAP messages of the debug adapter, that
 * don't throw when a value doesn't have the expected type (like `null` values, that DAP servers
 * may send for optional fields)
 */
object Json {

  def obj(value: ujson.Value): Option[ujson.Obj] =
    value match {
      case o: ujson.Obj => Some(o)
      case _ => None
    }

  def field(value: ujson.Value, key: String): Option[ujson.Value] =
    obj(value).flatMap(_.value.get(key))

  def objField(value: ujson.Value, key: String): Option[ujson.Obj] =
    field(value, key).flatMap(obj)

  /** The elements of an array field, empty if there's no such field, or if it's not an array */
  def arrField(value: ujson.Value, key: String): Seq[ujson.Value] =
    field(value, key).toSeq.flatMap {
      case a: ujson.Arr => a.value
      case _ => Nil
    }

  /** The objects of an array field */
  def objsField(value: ujson.Value, key: String): Seq[ujson.Obj] =
    arrField(value, key).flatMap(obj)

  def strField(value: ujson.Value, key: String): Option[String] =
    field(value, key).collect { case ujson.Str(s) => s }

  def numField(value: ujson.Value, key: String): Option[Double] =
    field(value, key).collect { case ujson.Num(n) => n }

  def boolField(value: ujson.Value, key: String): Option[Boolean] =
    field(value, key).collect { case ujson.Bool(b) => b }
}
