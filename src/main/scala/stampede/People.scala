package stampede
import breeze.linalg.*


// make a initState method that take in string and change the state of the person
class People(var position:DenseVector[Double]= DenseVector(0,0),val world: Simulation,var velocity: DenseVector[Double] = DenseVector(0,0)):
  // possibility to change the constructor variable of people into a vector of pos, veloctiy and ...)
  // and do vector/ matrix operation here. that probably more efficient
  def params = this.world.parameters
  def radius = this.params("rad")
  def agility = this.params("agl")
  def neighborRadius: Double = this.agility * this.radius * 0.5
  def getDistance(other: People) = norm(other.position - this.position) - other.radius - this.radius
  def speed = norm(this.velocity)

  def orientation = (normalize(this.velocity), normalize(DenseVector(-this.velocity(1), this.velocity(0))))
  private def truncate(quantity: DenseVector[Double], limit: Double) =
    val max = normalize(quantity) * limit
    if norm(quantity) < limit then quantity else max

  //def test =this.imaginaryCyl
    //world.actuallWalls.map(m => norm(m.pos - this.position) > 3.0)
  def isOut =
    val precision = this.world.doorWidth
    (this.position(0) <= this.world.doorX + precision) && (this.position(0) >= this.world.doorX) && (this.position(1) >= this.world.doorY) && (this.position(1) <= this.world.doorY + this.world.doorLength)
  private def isZeroVector(v: DenseVector[Double]) = v == DenseVector(0.0,0.0)
  def move() =

    val otherForce = this.avoidanceBrakingAndSeparation
    val avoidance = otherForce._1
    val braking = otherForce._2
    val separation = otherForce._3
    val firstPriority = avoidance
    val secondPriority = braking
    val combinedF = avoidance * params("avoi") + separation * params("sep") + braking * params("brk")  + seeking * params("sek")
    val ditheredF = //a alternative for combining the forces, not used in the gui
      if !isZeroVector(firstPriority) then
        firstPriority * 0.01
      else if !isZeroVector(secondPriority) then
        secondPriority * 0.5 + separation * 0.3
      else
        seeking * 0.5 + separation * 0.5

    val truncatedF = this.truncate(combinedF, this.params("mxf"))
    val acc = truncatedF /:/ params("mass")
    this.velocity = this.truncate(this.velocity + acc , this.params("mxs"))
    this.position = this.position + this.velocity
  // assume the door is only vertical
  private def seeking =
  
    val doorX = this.world.doorX
    val doorY = this.world.doorY
    val viableRangeY = (doorY, doorY + this.world.doorLength)
    val viableRangeX = (doorX, doorX + this.world.doorWidth)
    val targetPosY = math.max(math.min(this.position(1), viableRangeY._2), viableRangeY._1) //find the suitable x
    val targetPosX = math.max(math.min(this.position(0), viableRangeX._2), viableRangeX._1) //find the suitable y

    val desiredVelocity = normalize (DenseVector(targetPosX, targetPosY) - this.position) * params("mxs")
    desiredVelocity - this.velocity
  
  def cylinderLen = this.agility * norm(this.velocity) * radius * 5
  def getNeighbors = this.world.people.filter(p => p.getDistance(this) <= this.neighborRadius)  //not very efficient, space partition or caching to optimize
  def isUnderDetection(target: DenseVector[Double]) =

    target(1) >= 0 && target(1) <= this.cylinderLen  && target(0) + this.world.brickDiameter / 2 >= -this.radius && target(0) - this.world.brickDiameter / 2  <= this.radius
  private def avoidanceBrakingAndSeparation =
    val neighbors = this.getNeighbors
    val zeroVector = DenseVector(0.0,0.0)
    var avoidance = zeroVector
    var braking = zeroVector
    
    if norm(orientation._1) > 0 then //to avoid error on matrix left division
      val BricksWithNewOrigin = this.world.actuallWall(::, *) - this.position   //p2

      val dummyPos = DenseMatrix((-500.0, -500.0)).t
      val neighborMat = (neighbors.map(_.position).foldLeft(dummyPos)((m, p) => DenseMatrix.horzcat(m, p.toDenseMatrix.t)))(::, *) - this.position   //make neighbor matrix
      val basisMat = DenseMatrix.zeros[Double](2,2)   //to find a better way to create it
      basisMat(::, 0) := this.orientation._2
      basisMat(::, 1) := this.orientation._1        //new basis vectors
      val neighborNewCoordinates = basisMat \ neighborMat // neighbor´s coordinate in new cooridinate system
      val bricksNewCoordinates = basisMat \ BricksWithNewOrigin  //same for brick
      // after the change of coordinate,  to calculate the avoidance
      var potentialThreat: Option[DenseVector[Double]] = None
      for i <- bricksNewCoordinates(::, *) do // this for loop is to pick the closest threat
        if this.isUnderDetection(i) then 
          potentialThreat match
            case Some(value) if value(1) > i(1) => potentialThreat = Some(i)  
            case None => potentialThreat = Some(i)
            case _    =>

      val aviPotentialSteering = potentialThreat.map(br => if br(0) >= 0 then - orientation._2 else orientation._2) //if the threat is on the positive side of ori._2 we need opposite force

      avoidance = aviPotentialSteering.getOrElse(zeroVector) * this.speed
      // to calculate braking
      neighbors.indices.collectFirst{
        case j if neighbors(j).speed < this.speed && this.isUnderDetection(neighborNewCoordinates(::, j + 1)) =>
          braking = - this.velocity / math.max(norm(neighborNewCoordinates(::, j + 1)) - this.radius * 2, 1.0)
      }
    end if
    // for separation
    val sepSteerings = neighbors.map(n =>
      val d = this.position - n.position
      if isZeroVector(d) then
        zeroVector
      else
        (d / (norm(d) * norm(d))) * this.radius
    )
    val separation = sepSteerings.foldLeft(DenseVector(0.0, 0.0))((sum, ster) => sum + ster)


    (avoidance, braking, separation)  // normalize it or not















// if need more efficiency, The computation load can be decreased by observing that a character’s momentum serves to apply a low-pass filter to changes in steering force. So rather than compute several steering components each simulation step and average them together, we could instead select one steering component to compute and apply each frame, and depend on momentum (and perhaps some explicit damping of acceleration) to blend them together.



