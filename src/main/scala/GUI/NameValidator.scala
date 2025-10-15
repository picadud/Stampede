package GUI
import GUI.StampedeGUI.getFileName
import org.controlsfx.validation.{Severity, ValidationSupport, Validator}
import scalafx.scene.control.TextField


object NameValidator:

  def insertValidator(inputField: TextField) =

    //Enable validation tools
    val validation = ValidationSupport()


    //Checks that the field is not empty. Note that you have to specify the input type
    val emptyValidator = Validator.createEmptyValidator[String]("Name cannot be empty", Severity.ERROR)

    /**
     * Validates the input using Regex. If you don't feel comfortable using Regex, other validators, such as
     * predicateValidator can be used.
     */
    val componentValidator = Validator.createRegexValidator(
      "You can only use letter, number in the name",
      "[a-zA-Z0-9]+",
      Severity.ERROR
    )
    val noRepeatValidator = Validator.createPredicateValidator[String](
      {val saveNames = getFileName
      str => !saveNames.contains(str)},
      "repeated name, overwrite warning"
    )



    validation.registerValidator(inputField, false, Validator.combine(emptyValidator, componentValidator, noRepeatValidator))

  end insertValidator
