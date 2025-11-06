/* ==== PROBLEM : Asynchronous Login Simulator =======

Goal:
-> Build a small asynchronous login system in Scala that helps you practice thw following core concepts :
  - class / case class
  - object
  - Future
  - Either
  - EitherT from Cats
  - for-comprehension

-> You will simulate user authentication using a fake in-memory database, focusing on functional error handling, and asynchronous control flow rather than complex algorithms.

Requirements:
-> Define error hierarchy: Create a sealed trait to represent possible login errors.
   Example :
    sealed trait AuthError
    case class UserNotFound(username: String) extends AuthError
    case object InvalidPassword extends AuthError
    case class SystemError(message: String) extends AuthError

   -> Each error should describe a specific failure that could happen during login.

-> Define your models: Create simple domain models for users and credentials.
   Example :
    case class User(username: String, passwordHash: String, email: String)
    case class Credentials(username: String, password: String)

   -> Simulate password "hash" by reversing the password String.
   -> Ej: "12345" → "54321".
      Then, to check if a password is valid, just compare
      creds.password.reverse == user.passwordHash.

-> Implement authentication logic : Create an object AuthService with :
  1. A fake DB (just Scala Map) :
     Ej:  private val users = Map(
        "alice" -> User("alice", "321cba", "alice@example.com"),
        "bob"   -> User("bob", "drowssap", "bob@example.com")
      )

  2. An asynchronous method using EitherT :
      Ej: def login(creds: Credentials): EitherT[Future, AuthError, User]

     -> This function should:
      - Look up the user by username (in a Future).
      - If not found → return Left(UserNotFound(...)).
      - If found, check if the password matches (using the reverse rule).
      - If incorrect → return Left(InvalidPassword).
      - Otherwise → return Right(User).
      - Combine your validation steps using a for-comprehension inside EitherT.
 */

package exercise2

import cats.data.EitherT

import scala.concurrent.Future
import scala.concurrent.ExecutionContext.Implicits.global
import scala.util.{Failure, Success}

// 1. Define errors
sealed trait AuthError {
  def message: String
}

case class UserNotFound(username: String) extends AuthError {
  override def message: String = s"User not found: $username"
}

case object InvalidPassword extends AuthError {
  override def message: String = "Incorrect password"
}

case class SystemError(reason: String) extends AuthError {
  override def message: String = s"System error: $reason"
}

// 2. Define models
case class User(username: String, passwordHash: String, email: String)
case class Credentials(username: String, password: String)

// 3. Authentication logic
object AuthService {
  private val users = Map(
    "alice" -> User("alice", "321cba", "alice@example.com"),
    "bob" -> User("bob", "drowssap", "bob@example.com")
  )

  def login(credentials: Credentials): EitherT[Future, AuthError, User] = {
    for {
      user <- findByUsername(credentials.username)
      _ <- checkPassword(user, credentials.password)
    } yield user
  }

  private def findByUsername(username: String): EitherT[Future, AuthError, User] = {
    val user = users.get(username) match {
      case Some(user) => Right(user)
      case None => Left(UserNotFound(username))
    }

    EitherT.fromEither(user)
  }

  private def checkPassword(user: User, password: String): EitherT[Future, AuthError, User] = {
    val checkedPassword: Either[AuthError, User] = {
      if user.passwordHash == password.reverse then Right(user)
      else Left(InvalidPassword)
    }

    EitherT.fromEither(checkedPassword)
  }
}

object Main extends App {
  val tests = Seq(
    Credentials("alice", "abc123"), // Valid
    Credentials("alice", "wrongpass"), // invalid password
    Credentials("charlie", "something") // user not found
  )

  tests.foreach { creds =>
    val result = AuthService.login(creds).value // Future[Either[A, B]]
    result.onComplete {
      case Success(Right(user)) => println(s"Logged in: ${user.username}")
      case Success(Left(error)) => println(s"Error: ${error.message}")
      case Failure(ex) => println(s"Exception: ${ex.getMessage}")
    }
  }
}