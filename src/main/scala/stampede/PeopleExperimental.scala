//ignore this class, just a unfinished experiment
package stampede

import breeze.linalg._

class PeopleExperimental(val world: Simulation,var position:DenseMatrix[Double],var velocity: DenseMatrix[Double]):
  // possibility to change the constructor variable of people into a vector of pos, veloctiy and ...)
  // and do vector/ matrix operation here. that probably more efficient
  val maxSpeed = 0.0//this.world.maxSpeed
  val maxForce = 0.0//this.world.maxForce
  def n = position.cols
  val radius: Double = 10
  val mass: Double = 1
  val agility: Double = 2
  val orientation1 = this.velocity(::, *).map(v => normalize(v))
  val orientation2 = orientation1(::, *).map(o => DenseMatrix(-o(1), o(0)))
  private def truncate(f: DenseMatrix[Double], maxF: Double) =
    for j <- 0 until n do
      val fi = f(::, j)
      if norm(fi) > maxF then
        f(::, j) := normalize(fi) * maxF
    end for
    f

  def move() =
    //println(norm(this.avoidance))
    //println(this.seeking)
    val combinedF = this.seeking //+ this.avoidanceAndBraking._1 * 2.0 + this.avoidanceAndBraking._2 + this.separation * 3.0
    val truncatedF = this.truncate(combinedF, this.maxForce)
    val acc = truncatedF /:/ mass
    this.velocity = this.truncate(this.velocity + acc, this.maxSpeed)
    this.position = this.position + this.velocity
    //println(this.position)

  def seeking =
    val viableDoorRadius = (this.world.doorLength / 2 - radius)  //should give a error when smaller than 0
    val doorX = this.world.doorX
    val doorY = this.world.doorY
    val viableRange = (doorY - viableDoorRadius, doorY + viableDoorRadius)
    val targetPos = DenseMatrix.zeros[Double](2, n)
    targetPos(0, ::) := doorX
    for j <- 0 until n do
      this.position(1, j) match
        case lower if lower >= viableRange._2 => targetPos(1 to 1, j to j) := viableRange._2
        case higher if higher <= viableRange._1 => targetPos(1 to 1, j to j) := viableRange._1
        case _                                  => targetPos(1 to 1, j to j) := this.position(1, j)
    end for
    //println(targetPos)
    val desiredV = targetPos - this.position
    val normalizedDv = desiredV(::, *).map(v => normalize(v))
    normalizedDv * maxSpeed - this.velocity
  end seeking

  /*def imaginaryCyl =
    val len = this.agility * this.radius * norm(this.velocity)
    val interval1 = this.orientation._1 * (len / detectingConstant)
    val interval2 = -this.orientation._2 * (radius * 2 / detectingConstant)
    val startPoint1 = this.position + this.orientation._2 * this.radius
    val startPoint2 = this.position - this.orientation._2 * this.radius
    val boundary1 = {
      for i <- (1 to detectingConstant) yield
        (startPoint1 + interval1 * i.toDouble, i)
    }
    val boundary2 = {
      for i <- (1 to detectingConstant) yield
        (boundary1.last._1 + interval2 * i.toDouble, i)
    }
    val boundary3 = {
      for i <- (1 to detectingConstant) yield
        (startPoint2 + interval1 * i.toDouble, i)
    }
    IndexedSeq(boundary1, boundary2, boundary3)*/


