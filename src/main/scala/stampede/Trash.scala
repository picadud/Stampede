package stampede

//failed code compilation
class Trash {
 
  /* failed way to implement avoidance
  def avoidance =
    val anchor1 = this.position + this.radius * this.orientation._2
    val anchor3 = this.position - this.radius * this.orientation._2
    val immediateThreat = getObstacles.minByOption(obstacle => math.min(norm(obstacle - anchor1), norm(obstacle - anchor3))) // record anchor in getObastace to optimize
    println(immediateThreat.getOrElse("no"))
    immediateThreat match
      case Some(threat) =>
        val toThreat = threat - this.position
        (toThreat dot orientation._2) match
          case positive if positive > 0 => -orientation._2
          case _ => orientation._2
      case None => DenseVector(0.0, 0.0)

  def getObstacles: Seq[DenseVector[Double]] =

    val anchor1 = this.position + this.radius * this.orientation._2 // right hand side
    val anchor2 = this.position + this.radius * this.orientation._2 + this.imaginaryCyl * this.orientation._1
    val anchor3 = this.position - this.radius * this.orientation._2
    val anchor4 = this.position - this.radius * this.orientation._2 + this.imaginaryCyl * this.orientation._1

    def boundaryLineTest(wall: Brick): Seq[DenseVector[Double]] =
      // to filter out the wall behind
      val toWall = (wall.pos - this.position)

      val directionTest = toWall dot this.orientation._1
      var obstacles = Seq.empty[DenseVector[Double]]
      if directionTest <= 0 then
        Seq.empty[DenseVector[Double]]
      else // here I will test for all four side of a wall, I may optimize it later

        def equationHelper(firstAnchor: DenseVector[Double], secondAnchor: DenseVector[Double], variable: Double, upperlimit: Double, lowerLimit: Double, isX: Boolean): Unit =
          if isX then
            val y = (secondAnchor(1) - firstAnchor(1)) / (secondAnchor(0) - firstAnchor(0)) * (variable - firstAnchor(0)) + firstAnchor(1)
            val isWithinCyl = norm(DenseVector(variable, y) - this.position) < norm(anchor4 - this.position) //not that precise
            if y <= upperlimit && y >= lowerLimit && isWithinCyl then
              obstacles = obstacles.appended(DenseVector(variable, y))
            else
            val x = (secondAnchor(0) - firstAnchor(0)) / (secondAnchor(1) - firstAnchor(1)) * (variable - firstAnchor(1)) + firstAnchor(0)
            val isWithinCyl = norm(DenseVector(variable, x) - this.position) < norm(anchor4 - this.position)
            if x <= upperlimit && x >= lowerLimit && isWithinCyl then obstacles = obstacles.appended(DenseVector(x, variable))

        val cylLines = Seq((anchor1, anchor2), (anchor3, anchor4), (anchor2, anchor4))
        cylLines.foreach(line => equationHelper(line._1, line._2, wall.leftX, wall.bottomY, wall.topY, true))
        cylLines.foreach(line => equationHelper(line._1, line._2, wall.bottomY, wall.rightX, wall.leftX, false))
        cylLines.foreach(line => equationHelper(line._1, line._2, wall.rightX, wall.bottomY, wall.topY, true))
        cylLines.foreach(line => equationHelper(line._1, line._2, wall.topY, wall.rightX, wall.leftX, false))

        obstacles
    end boundaryLineTest

    this.world.walls.flatMap(boundaryLineTest(_)).toSeq
  end getObstacles*/
//semi failed way for avoidance, braking, and separation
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
      Seq.empty
      //for i <- (1 to detectingConstant) yield
        //(boundary1.last._1 + interval2 * i.toDouble, i)
    }
    val boundary3 = {
      for i <- (1 to detectingConstant) yield
        (startPoint2 + interval1 * i.toDouble, i)
    }
    IndexedSeq(boundary1, boundary2, boundary3)
  def avoidanceAndBrakingAndSep = // change the color of the cyl in gui to mark alert
    val zeroVector = DenseVector(0.0, 0.0)
    val detectors = imaginaryCyl
    //println(detectors.map(_.mkString(",")).mkString(","))
    // avoidance part
    val walls = this.world.walls
    val onBoundary1 = detectors.head.collectFirst{case (pos, i) if walls.exists(_.isInside(pos)) => i }
    val onBoundary3 = detectors.last.collectFirst{case (pos, i) if walls.exists(_.isInside(pos)) => i }
    val onBoundary2 = detectors(1).collect{case (pos, i) if walls.exists(_.isInside(pos)) => i }
    val avoidance = (onBoundary1, onBoundary3, onBoundary2) match
      case (None, None, endLine) if endLine.isEmpty =>
        zeroVector
      case (Some(one), Some(three), _) =>
        if one <= three then -this.orientation._2 else this.orientation._2
      case (Some(one), None, _) =>
        -this.orientation._2
      case (None, Some(three), _) =>
        this.orientation._2
      case(None, None, endLine) =>
        if endLine.count(_ >= detectingConstant / 2 ) > (endLine.length / 2)  then this.orientation._2 else -this.orientation._2
    // braking part
    val people = this.world.people
    val allDetectors = detectors.flatten
    val neighbors = people.filter(p => p != this && p.getDistance(this) <= this.neighborRadius)
    val slowerPeopleInFront = neighbors.exists(p => allDetectors.exists(dec =>p.isInside(dec._1)) && p.speed < this.speed)
    val braking = if slowerPeopleInFront then (- this.orientation._1) * this.speed / 2.0 else zeroVector

    val steerings = neighbors.map(n =>
      val r = this.position - n.position
      r / math.pow(norm(r), 2)
    )
    val sep = steerings.foldLeft(DenseVector(0.0,0.0))((sum, ster) => sum + ster)
    (avoidance, braking, sep)*/
  //ineffient way to paint wall
         /*for i <- wall(::, *) do
        val x = i(0) - brickRadius
        val y = i(1) - brickRadius
        //println((x,y))
        gc.fillOval(x, y, brickRadius * 2, brickRadius * 2)*/
// repeated implementation for a sliders
      /*val avoiSlider = new Slider(0, 10, params("avoi"))
      val avoiLabel = new Label("avoidance:" + avoiSlider.value.apply())
      avoiSlider.value.onChange {
        thisSim.changeParams("avoi", avoiSlider.value.apply())
        avoiLabel.text = "avoi: " + roundAt2(avoiSlider.value.apply())
      }*/
      
// to complicated way to implement addonperson in gui
    /*canvas.onMouseClicked =
      (rightC) =>
        gc.setStroke(Color.Red)
        val r = 5
        gc.strokeOval(rightC.getX - r, rightC.getY - r, r * 2, r * 2)
        if rightC.getButton == MouseButton.Secondary then
          val addPersonButton = new MenuItem("add one person"):
            onAction =
              (selected) =>
                thisSim.addOnePerson(rightC.getX, rightC.getX)
          val addingMenu = new Menu():
            items += addPersonButton*/

}
