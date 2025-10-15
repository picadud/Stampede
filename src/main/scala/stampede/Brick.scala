package stampede

import breeze.linalg._

case class Brick (start: DenseVector[Double], end: DenseVector[Double]):
  val brickDiameter: Double = 4
  val path = end - start
  val orientation = normalize(path)
  def fillBrick =
    val n = (norm(path) / brickDiameter).ceil.toInt
    val mat = DenseMatrix.zeros[Double](2, n + 1)
    for i <- 0 until n + 1 do
      mat(::, i) := start + orientation * i.toDouble * brickDiameter
    mat
  /*val leftX = pos(0)
  val rightX = pos(0) + width
  val topY = pos(1)
  val bottomY = pos(1) + length*/
  /*def fillBrick =
    val col = (width / brickDiameter).round.toInt   //number of column bricks
    val row = (length / brickDiameter).round.toInt  //number of row bricks
    val mat = DenseMatrix.zeros[Double](2, (col + row) * 2) //matrix for all bricks
    for i <- 0 until col do 
      mat(::, 2 * i) := DenseVector(leftX + i * brickDiameter, topY)
      mat(::, 2 * i + 1) := DenseVector(leftX + i * brickDiameter, bottomY)
    for i <- 0 until row do
      mat(::, col * 2 + 2 * i) := DenseVector(leftX, topY + i * brickDiameter )
      mat(::, col * 2 + 2 * i + 1) := DenseVector(rightX, topY + i * brickDiameter)
    mat*/

  /*def isInside(detector: DenseVector[Double]): Boolean =
    detector(0) >= leftX && detector(0) <= rightX && detector(1) >= topY && detector(1) <= bottomY*/
