package stampede
import upickle.default.*
case class SimuData(name: Option[String],  date: String, people: Array[(Array[Double],Array[Double])], bricks: Array[Double], params: Array[(String, Double)], doorPos: Array[Double] ) derives ReadWriter


