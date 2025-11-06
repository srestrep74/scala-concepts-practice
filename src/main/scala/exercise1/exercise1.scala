package exercise1

/* ======= Explanation ========

Create a validation system and register of users that use classes, case classes, objects, Either and EitherT .

*/


/* ============ TEMPLATE =====================

import cats.data.EitherT
import cats.implicits.*

import scala.concurrent.Future
import scala.concurrent.ExecutionContext.Implicits.global
import scala.util.{Failure, Success}


// 1. Define errors
sealed trait ValidationError
// ... error case classes

// 2. Define models
case class User(/*...*/)
case class ValidUser(/*...*/)

// 3. Implement validator
object UserValidator {
  def validateName(name: String): Either[ValidationError, String] = {
    // Implementation
  }

  def validateEmail(email: String): Either[ValidationError, String] = {
    // Implementation
  }

  def validateAge(age: Int): Either[ValidationError, Int] = {
    // Implementation
  }

  def registerUser(name: String, email: String, age: Int): EitherT[Future, ValidationError, ValidUser] = {
    // Implementation
  }
}

object Main extends App {
  // Test code

  def testRegister(name: String, email: String, age: Int): Unit = {
    val result = UserValidator.registerUser(name, email, age).value

    result match {
      case Success(Right(validatedUser)) => println(s"User registered: ${validatedUser.user.name}")
      case Success(Left(error)) => println(s"Error: ${/*Format error*/}")
      case Failure(exception) => println(s"Exception: ${exception.getMessage}")
    }
  }

  // Test cases
  testRegister("Ana López", "ana@example.com", 25)
  testRegister("Jo", "jose@example.com", 30) // Short name
  testRegister("Carlos", "carlos.example.com", 28) // Email without @
  testRegister("María", "maria@example.com", 10) // Minor
}
*/

import cats.data.EitherT

import scala.concurrent.Future
import scala.concurrent.ExecutionContext.Implicits.global
import scala.util.{Failure, Success}

import java.time.Instant


// 1. Define errors
sealed trait ValidationError {
  def message: String
}

case class InvalidName(reason: String) extends ValidationError {
  override def message: String = s"Invalid name: $reason"
}

case class InvalidEmail(reason: String) extends ValidationError {
  override def message: String = s"Invalid name: $reason"
}

case class InvalidAge(age: Int, reason: String) extends ValidationError {
  override def message: String = s"Invalid age ($age): $reason"
}

// 2. Define models
case class User(name: String, email: String, age: Int)
case class ValidUser(user: User, timestamp: Long)

// 3. Implement validator
object UserValidator {
  def validateName(name: String): Either[ValidationError, String] = {
    if name.length < 3 || name.isEmpty then Left(InvalidName("must have at least 3 characters"))
    else Right(name)
  }

  def validateEmail(email: String): Either[ValidationError, String] = {
    val pattern = "^[^@\\s]+@[^@\\s]+\\.[^@\\s]+$".r

    if pattern.matches(email) then Right(email)
    else Left(InvalidEmail("must contain @ and a dot after it"))
  }

  def validateAge(age: Int): Either[ValidationError, Int] = {
    if age >= 13 & age <= 120 then Right(age)
    else Left(InvalidAge(age, "must be between 13 and 120"))
  }

  def registerUser(name: String, email: String, age: Int): EitherT[Future, ValidationError, ValidUser] = {
    val validatedUser = for {
      validName <- validateName(name)
      validEmail <- validateEmail(email)
      validAge <- validateAge(age)
    } yield ValidUser(User(validName, validEmail, validAge), Instant.now().toEpochMilli) // Either[ValidationError, ValidUser]

    EitherT(Future.successful(validatedUser)) // EitherT[Future[Either]]
  }
}

object Main extends App {
  // Test code

  private def testRegister(name: String, email: String, age: Int): Unit = {
    val result = UserValidator.registerUser(name, email, age).value

    result.onComplete {
      case Success(Right(validatedUser)) => println(s"User registered: ${validatedUser.user.name}, timestamp: ${validatedUser.timestamp}")
      case Success(Left(error)) => println(s"Error: ${error.message}")
      case Failure(exception) => println(s"Exception: ${exception.getMessage}")
    }
  }

  // Test cases
  testRegister("Ana López", "ana@example.com", 25)
  testRegister("Jo", "jose@example.com", 30) // Short name
  testRegister("Carlos", "carlos.example.com", 28) // Email without @
  testRegister("María", "maria@example.com", 10) // Minor
}

