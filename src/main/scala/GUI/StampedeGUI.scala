package GUI

import scalafx.application.JFXApp3
import scalafx.animation.AnimationTimer
import scalafx.scene.{Scene, control}
import scalafx.scene.paint.*
import scalafx.scene.canvas.*
import scalafx.scene.layout.*
import scalafx.geometry.Insets
import scalafx.scene.control.*
import scalafx.scene.control.Alert.AlertType
import scalafx.scene.input.*
import stampede.*
import breeze.linalg.*
import scala.language.postfixOps
import upickle.default.*



object StampedeGUI extends JFXApp3:
  //for files
  val dataPath = "src/main/saves/"  //define the relative path for the save folder
  val defautSave = dataPath + "defaultSave/default.json"   //define the path for the default save
  val userSaves = dataPath + "userSaves/"
  val fileFormat = ".json"
  val defaultData: SimuData = read[SimuData](os.read(os.Path(defautSave, base = os.pwd)))
  def getFileName = os.list(os.Path(userSaves, base = os.pwd)).map(path => path.last.takeWhile(char => char != '.'))


  var thisSim = Simulation(defaultData) //define the simulation used in the program

  def start() =
    stage = new JFXApp3.PrimaryStage:
      title = "Stampede"
      width = 850
      height = 700

    val view1 = new AnchorPane // the main menu
    val view2 = new BorderPane  // the simulation page
    val mainScene = Scene(parent = view1)
    stage.scene = mainScene

    // to create the interface for the main menu
    val options = new VBox:
      spacing = 30

      val newSim = new Button("New Sim"):
        prefWidth = 200
        prefHeight = 100
        onAction = (event) =>
          thisSim = Simulation(defaultData)
          mainScene.root = view2
      end newSim
      
      val loadSim = new MenuButton("Load Sim"):        
        prefWidth = 200
        prefHeight = 100
        onMouseClicked = (event) =>
          val saveItems = getFileName.map(saveName => new MenuItem(saveName))
          saveItems.foreach(save =>
            save.onAction = (event) =>
              val dataPath = userSaves + save.text.value + fileFormat
              val userData = read[SimuData](os.read(os.Path(dataPath, base = os.pwd)))
              thisSim = Simulation(userData)
              mainScene.root = view2
          )
          items = saveItems
      end loadSim
      
      val continueButton = new Button("continue"):
        prefWidth = 200
        prefHeight = 100        
        onAction = event => mainScene.root = view2
      end continueButton
      
      children = Array(newSim, loadSim, continueButton)
    end options
    view1.children = Array(options)
    // put the options in place
    AnchorPane.setTopAnchor(options, 200)
    AnchorPane.setBottomAnchor(options, 200)
    AnchorPane.setLeftAnchor(options, 300)
    AnchorPane.setRightAnchor(options, 300)
    //end of the main menu

    // creating the canvas part
    val stack = new StackPane()
    val canvas1 = new Canvas(800, 650)    // frist canvas for the simulation
    val canvas2 = new Canvas(800, 650)   // second canvas for interactivity
    var doorMovingMode = false

    //implement the graphics
    val gc1 = canvas1.graphicsContext2D
    val gc2 = canvas2.graphicsContext2D
    
    def clearAll(gc: GraphicsContext) =
      gc.clearRect(0, 0, canvas1.width.value, canvas1.height.value)
    def people = thisSim.people
    def wall = thisSim.actuallWall
    val brickRadius = thisSim.brickDiameter
    def paintPeople() =
      for i <- people do
        val r = i.radius
        val x = i.position(0)
        val y = i.position(1)
        val aim = i.position + i.cylinderLen * i.orientation._1
        gc1.setStroke(Color.Blue)
        gc1.strokeOval(x - r, y - r, r * 2, r * 2) 
        gc1.setStroke(Color.Brown)
        gc1.strokeLine(x, y, aim(0), aim(1))
        gc1.setStroke(Color.Black)
    def paintDoor() =
      gc1.setStroke(Color.Violet)
      gc1.strokeRect(thisSim.doorX, thisSim.doorY, thisSim.doorWidth, thisSim.doorLength)
      gc1.setStroke(Color.Black)
    def paintWalls() =
      for i <- wall(::, *) do
        val r = brickRadius
        gc1.fillRect(i(0) - r, i(1) - r, r * 2, r * 2)
    def paintDoorMovingSign() =
      if doorMovingMode then
        gc1.setFill(Color.Red)
        gc1.fillText("The Door is moving !", 10, 20)
        gc1.setFill(Color.Black)

    def paint() =
      clearAll(gc1)
      paintDoorMovingSign()
      paintDoor()
      paintWalls()
      paintPeople()
    end paint
    
    val numberOfPeople = new Label("Number of people: 0")
    // things that updates every frame
    val timer = AnimationTimer(_ =>
      paint()
      thisSim.update()
      numberOfPeople.text = "Number of people: " + thisSim.numberOfPeople
    )

    stack.children += canvas1
    stack.children += canvas2

    // interactivity part of the canvas
    canvas2.onMouseClicked =
      (mouseEvent) =>
        if mouseEvent.getButton.compareTo(MouseButton.Primary) == 0 && mouseEvent.getClickCount == 2 then
          thisSim.addOnePerson(mouseEvent.getX, mouseEvent.getY)
          paint()

    mainScene.onKeyPressed =
      key =>
        if key.getCode.compareTo(KeyCode.Control) == 0 then
          doorMovingMode = !doorMovingMode
          paint()
          
    canvas2.onMousePressed =
      (pressed) =>
        val x0 = pressed.getX; val y0 = pressed.getY
        canvas2.onMouseDragged  =
          (dragged) =>
            val x1 = dragged.getX; val y1 = dragged.getY
            clearAll(gc2)
            //sign for moving the door
            if dragged.getButton.compareTo(MouseButton.Primary) == 0 && doorMovingMode then //to move the door
              thisSim.changeDoorPos(x1, y1)
              paint()
            else if dragged.getButton.compareTo(MouseButton.Primary) == 0 then //to draw the line for the new wall
              gc2.strokeLine(x0,y0, x1, y1)
            else //to draw the rec area for breaking walls
              gc2.strokeRect(math.min(x0, x1), math.min(y0, y1), (x1 - x0).abs, (y1 - y0).abs)
            dragged.setDragDetect(true) //somehow I need to add this to get rid of a bug
            canvas2.onMouseReleased  =
              (released) =>
                if dragged.isDragDetect && !doorMovingMode then //pop up alert for adding and breaking walls
                  if dragged.getButton.compareTo(MouseButton.Primary) == 0 then  // left click to add walls
                    val alert = new Alert(AlertType.Confirmation) {
                      initOwner(stage)
                      title = "Confirmation: Adding a Wall"
                      contentText = "Do you want to add a Wall here?"
                  }
                    val result = alert.showAndWait()
                    result match
                      case Some(ButtonType.OK) =>
                        val x2 = released.getX; val y2 = released.getY
                        this.thisSim.addWall(x0, y0, x2, y2)
                        paint()
                      case _                   =>

                  else //right click to break walls
                    val alert = new Alert(AlertType.Confirmation) {
                      initOwner(stage)
                      title = "Confirmation: Breaking walls"
                      contentText = "Do you want to break those walls?"
                  }
                    val result = alert.showAndWait()
                    result match
                      case Some(ButtonType.OK) =>
                        val x2 = released.getX; val y2 = released.getY
                        thisSim.breakWall(math.min(x0, x2), math.min(y0, y2), (x2 - x0).abs, (y2 - y0).abs)
                        paint()
                      case _                   =>
                  end if
                  clearAll(gc2)
                end if
                dragged.setDragDetect(false)

    val center = stack

    // left part of view2 with the sliders and the buttons
    val left = new VBox:
      prefHeight = 700
      prefWidth = 200
      margin = Insets(10, 0, 0, 10)
      spacing = 5
    def roundAt2(n: Double): Double =
      val s = math.pow(10, 2)
      (n * s).round / s
    def params = thisSim.parameters
    val vParams = params.toVector.sortBy((str, n) => str.length)
    val labels = vParams.map((name, value) => new Label(name + ": " + roundAt2(math.log10(value))))
    val sliders = vParams.map((name, value) => new Slider(-2, 3, math.log10(value)))
    val names = vParams.map(n => n._1)
    val n = names.length
    for i <- 0 until n do
      sliders(i).value.onChange{
        thisSim.changeParams(names(i), math.pow(10,sliders(i).value.apply()))
        labels(i).text = names(i) + ": " + roundAt2(sliders(i).value.apply())
        paint()

      }
    val sliderAndLabels: Array[scalafx.scene.Node] = Array.tabulate(n)(i => Array(labels(i), sliders(i))).flatten
    val addingButton = new Button("add 50 people"):
      onAction = (event) =>
        thisSim.generatePeope(50)
        paintPeople()
    val killingButton = new Button("kill 50 people"):
      onAction = (event) =>
        thisSim.people.dropRightInPlace(50)
        paint()
    val buttonHbox = new HBox():
      children += addingButton
      children += killingButton
    //val defaulParam: Map[String, Double] = Map("avoi" -> 2.5, "sep" -> 2, "brk" -> 0.5, "sek" -> 0.2, "mxs" -> 1, "mxf" -> 1, "agl" -> 1.5, "rad" -> 10, "mass" -> 1 )

    val pauseButton = new Button("Resume"):
      onAction = (event) =>
        text.value match
          case "Pause" =>
            timer.stop()
            text = "Resume"
          case "Resume" =>
            timer.start()
            text = "Pause"
          case _        =>   //throw an error

    val tickButton = new Button("tick"):
      onAction = event =>
        for i <- 0 until 10 do
          paint()
          thisSim.update()
    val initiateButton = new Button("initiate"):
      onAction = event => paint()
    val buttonTiles = new TilePane():
      children = Array(initiateButton, pauseButton, addingButton, killingButton, tickButton)
      vgap = 10
    left.children = sliderAndLabels
    left.children += buttonTiles
    left.children += numberOfPeople
    
    // top menu bar
    val menu = new Menu("File"):
      val saveItem = new MenuItem("Save"):
        onAction = event =>
          var name = thisSim.name
          if name.isEmpty then  //if it's a new simulation then the name will be empty therefore need a name for saving
            val dialog = new TextInputDialog():
              initOwner(stage)
              title = "Name the simulation"
              headerText = "Please give the Simulation a name before saving"
              contentText = "Please enter the name(only letter,number and dot are accepted): "
              NameValidator.insertValidator(editor)

            name = dialog.showAndWait()
            val saveNames = getFileName
            name match
              case Some(nameValue) if !nameValue.matches("[a-zA-Z0-9]+") =>
                 new Alert(AlertType.Information, "Input can only contain letters and numbers").showAndWait()
              case Some(nameValue) if saveNames.contains(nameValue)      =>
                 val overwritingComfirm = new Alert(AlertType.Confirmation):
                     initOwner(stage)
                     contentText = "Are you sure you want to overwrite the save: " + nameValue
                 val result = overwritingComfirm.showAndWait()
                 result match
                   case Some(ButtonType.OK) => thisSim.name = name
                   case _                   => //nothing
              case None                                                  =>
                new Alert(AlertType.Information, "Input can't be empty").showAndWait()
              case _                                                     => thisSim.name = name

          if thisSim.name.nonEmpty then //if the name is not empty(anymore) then it will save it
            val dataPath = userSaves + name.get + fileFormat
            os.write.over(os.Path(dataPath, base = os.pwd) , write(thisSim.saveSimu))  // to change to into custom name file
            new Alert(AlertType.Information, "Simulation saved").showAndWait()
          else
            new Alert(AlertType.Information, "unsuccessful saving").showAndWait()

      val returnToMenu = new MenuItem("main Menu"):
        onAction = event =>
          if pauseButton.text.value == "Pause" then
            pauseButton.fire()
          clearAll(gc1)
          mainScene.root = view1
      items = Array(returnToMenu, saveItem)
    end menu

    val top = new MenuBar:
      menus = Array(menu)
    end top
    view2.top = top
    view2.center = center
    view2.left = left


  end start
end StampedeGUI

