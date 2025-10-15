package stampede
import breeze.linalg.*

import scala.collection.mutable
import scala.util.Random
import scala.collection.mutable.{ArrayBuffer, Map}

class Simulation(val data: SimuData):
  var name: Option[String] = data.name
  val worldLength: Double = 600
  val worldWidth: Double = 600
  private val defaultParameters = Map.from(data.params)
  val parameters: Map[String, Double] = this.defaultParameters
  def doorLength: Double = parameters("doorLength")
  def doorWidth: Double = parameters("doorWidth")
  var doorPos: DenseVector[Double] = DenseVector(data.doorPos)
  def doorX = doorPos(0)
  def doorY = doorPos(1)
  val people: ArrayBuffer[People] = ArrayBuffer.from(loadPeople)
  var actuallWall: DenseMatrix[Double] = this.loadWalls
  val brickDiameter = Brick(DenseVector(0.0, 0.0), DenseVector(0.0, 0.0)).brickDiameter

  def numberOfPeople = this.people.length
  def update() =
    this.people.foreach(_.move())
    this.people.filterInPlace(p => !p.isOut)

  private def loadPeople =
    for i <- data.people.indices yield
     People(new DenseVector(data.people(i)._1), this, new DenseVector(data.people(i)._2))
  private def loadWalls =
    val n = data.bricks.length / 2
    new DenseMatrix(2, n, data.bricks)

  def generatePeope(n: Int) =
    val randomPostions =
      for i <- 0 until n yield
        val x = Random.between(this.parameters("rad"), this.worldWidth - this.parameters("rad"))
        val y = Random.between(this.parameters("rad"), this.worldLength - this.parameters("rad"))
        DenseVector(x, y)
    for i <- randomPostions do
      people.append(People(i, this))
  end generatePeope

  def addOnePerson(x: Double, y: Double) =
    val pos = DenseVector(x, y)
    this.people.append(People(pos, this))
  def changeParams(key: String, value: Double) =
    this.parameters.get(key) match
      case Some(_) => this.parameters(key) = value
      case None        => // to report some kind of error, corrupt gui file/ parameter file
  def addWall(x0: Double, y0: Double, x1: Double, y1: Double) =
    val newWall = new Brick(DenseVector(x0, y0), DenseVector(x1, y1))
    this.actuallWall = DenseMatrix.horzcat(this.actuallWall, newWall.fillBrick)
  def breakWall(x: Double, y: Double, width: Double, height: Double) =
    def breakThis(i: Array[Double]) = i(0) <= x + width && i(0) >= x && i(1) <= y + height && i(1) >= y
    /*this.actuallWall = this.actuallWall(::, *).map{
      case i if i(0) <= x + width && i(0) >= x && i(1) <= y + height && i(1) >= y => DenseVector(0.0, 0.0)
      case not  => not
    }*/
    val brickArray = this.actuallWall.data.sliding(2, 2).toArray
    val brickLeft = brickArray.filter(i => !breakThis(i)).flatten
    val n = brickLeft.length / 2
    this.actuallWall = new DenseMatrix(2, n, brickLeft)



  def changeDoorPos(x: Double, y: Double) =
    this.doorPos = DenseVector(x, y)

  def saveSimu =
    val peopleData = this.people.map(p => p.position.data -> p.velocity.data).toArray
    val paramData = this.parameters.toArray
    val wallData = this.actuallWall.data
    val date = java.time.LocalDate.now.toString
    SimuData(this.name, date, peopleData, wallData, paramData, this.doorPos.data)

// please ignore the following
    //val peopleNew: PeopleExperimental = PeopleExperimental(this, DenseMatrix.zeros[Double](2,0), DenseMatrix.zeros[Double](2,0))
  //def n = peopleNew.n

  /*def generatePeople(isExp: Boolean, number: Int) =
    val ranPos = DenseMatrix.rand(2, number)
    val fixedrandPos = ranPos * this.worldWidth // to change if the world is not square
    this.peopleNew.position = DenseMatrix.horzcat(this.peopleNew.position, fixedrandPos)
    this.peopleNew.velocity = DenseMatrix.horzcat(this.peopleNew.velocity, DenseMatrix.zeros[Double](2, number))*/

    
        










