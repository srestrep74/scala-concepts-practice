/* ==== PROBLEM : User profile fetcher with optional data =======

Goal:
-> Build a small asynchronous user profile service that combines :
  - Multiple asynchronous operations using Future .
  - Error handling with EitherT .
  - Optional data with OptionT .
  - Compositional flow with for-comprehensions ,

Requirements:
-> Define error hierarchy: Create a sealed trait to represent possible login errors.
   Example :
   sealed trait ServiceError {
    def message: String
   }
   case class UserNotFound(username: String) extends ServiceError {
     def message = s"User not found: $username"
   }
   case class ProfileNotFound(username: String) extends ServiceError {
     def message = s"No profile found for user: $username"
   }
   case class SystemFailure(reason: String) extends ServiceError {
     def message = s"System failure: $reason"
   }

-> Define models
   Example :
    case class User(username: String, email: String)
    case class Profile(username: String, bio: String, age: Int)
    case class FullProfile(user: User, profile: Profile)

-> Create 2 fake asynchronous repositories
   Example :
   object UserRepo {
      private val users = Map(
        "alice" -> User("alice", "alice@example.com"),
        "bob"   -> User("bob", "bob@example.com")
      )

      def findUser(username: String): Future[Option[User]] =
        Future {
          Thread.sleep(200) // simulate latency
          users.get(username)
        }
    }

    object ProfileRepo {
      private val profiles = Map(
        "alice" -> Profile("alice", "Scala enthusiast", 29)
        // intentionally missing bob’s profile
      )

      def findProfile(username: String): Future[Option[Profile]] =
        Future {
          Thread.sleep(300) // simulate latency
          profiles.get(username)
        }
    }

-> Implement the service (object ProfileService):
    - def getFullProfile(username: String): EitherT[Future, ServiceError, FullProfile]

    Behavior:
    - Fetch user via UserRepo.findUser
    - If not found → Left(UserNotFound(...))
    - Fetch profile via ProfileRepo.findProfile
    - If not found → Left(ProfileNotFound(...))
    - Combine both into FullProfile(user, profile)

    Hint:
    - Use OptionT to deal with optional results cleanly.
    - Convert from OptionT → EitherT when needed.
    - Wrap everything inside a single for-comprehension.
 */


package exercise3

import cats.data.{EitherT, OptionT}

import scala.concurrent.Future
import scala.concurrent.ExecutionContext.Implicits.global
import scala.util.{Failure, Success}

// 1. Define errors
sealed trait ServiceError {
  def message: String
}

case class UserNotFound(username: String) extends ServiceError {
  override def message = s"User not found: $username"
}

case class ProfileNotFound(username: String) extends ServiceError {
  override def message = s"No profile found for user: $username"
}

case class SystemFailure(reason: String) extends ServiceError {
  override def message = s"System failure: $reason"
}

// 2. Define models
case class User(username: String, email: String)
case class Profile(username: String, bio: String, age: Int)
case class FullProfile(user: User, profile: Profile)

// 3. Define Mocks Repositories
object UserRepo {
  private val users = Map(
    "alice" -> User("alice", "alice@example.com"),
    "bob"   -> User("bob", "bob@example.com")
  )

  def findUser(username: String): Future[Option[User]] =
    Future {
      users.get(username)
    }
}

object ProfileRepo {
  private val profiles = Map(
    "alice" -> Profile("alice", "Scala enthusiast", 29)
    // intentionally missing bob’s profile
  )

  def findProfile(username: String): Future[Option[Profile]] =
    Future {
      profiles.get(username)
    }
}

// 4. Create ProfileService
object ProfileService {
  def getFullProfile(username: String): EitherT[Future, ServiceError, FullProfile] = {
    val userE = OptionT(UserRepo.findUser(username))
      .toRight[ServiceError](UserNotFound(username)) // Pass OptionT -> EitherT[F, E, A] . .toRight[SuperType](ErrorType)
    val profileE = OptionT(ProfileRepo.findProfile(username))
      .toRight[ServiceError](ProfileNotFound(username))

    // NOTE: The explanation of why we have to specify the superType in .toRight[]() is at the bottom of this file .

    for {
      user <- userE
      profile <- profileE
    } yield FullProfile(user, profile)

    // NOTE: To understand why a for is needed, see section 2 below .
    // NOTE: Also , to understand better how Future works , see last section behind .
  }
}

object Main extends App {
  val tests = Seq("alice", "bob", "charlie")

  tests.foreach { username =>
    val result = ProfileService.getFullProfile(username).value

    result.onComplete {
      case Success(Right(full)) => println(s"Found profile: ${full.user.username}, bio=${full.profile.bio}")
      case Success(Left(error)) => println(s"Error: ${error.message}")
      case Failure(exception) => println(s"Exception: ${exception.getMessage}")
    }
  }
}

/* === Why is needed to specify SuperType on .toRight() ? ========

-> Whe defined an error hierarchy . This means UserNotFound, ProfileNotFound, SystemFailure are subtypes of ServiceError .
-> This allows to treat them in a general form doesn´t matter which exactly error is , we know is a type of ServiceError .

-> When we do .toRight :
  OptionT(UserRepo.findUser(username))
      .toRight(UserNotFound(username))

  The .toRight method has this signature : def toRight[E](ifNone: => E): EitherT[F, E, A] .
  This means we select explicitly what type E it will be Left inside EitherT .
  -> So the compiler deduces : EitherT[Future, UserNotFound, User]

-> The problem here is that not all our EitherTs returns the same error type .
-> Some return UserNotFound, others ProfileNotFound, but for combine them in a for-comprehension , Cats needs that both have the same error type.

-> Why Cats needs both the same error type ?

  In a for-comprehension with EitherT :
  for {
    user <- userE
    profile <- profileE
  } yield FullProfile(user, profile)

  -> Cats needs to know what is the unique type of error (L) that it can propagate if something fails .
  -> If userE has EitherT[Future, UserNotFound, User] , and profileE has EitherT[Future, ProfileNotFound, Profile],
     the compiler doesn´t knows which "wins" or how to merge these errors, they are distinct error types.
  -> To solve this, we must unify them using a superType , in this case, ServiceError .

-> Solution : Specify parent type

    When we do :
    OptionT(UserRepo.findUser(username))
      .toRight(UserNotFound(username))

    -> We are saying explicitly to the compiler: "Otherwise UserNotFound is a subtype, treat it such as ServiceError to be compatible with other EitherTs of the same type".
    -> Because of this, the final type is : EitherT[Future, ServiceError, User] ; and the other one also EitherT[Future, ServiceError, Profile] .

* */

/* ==== Understanding service ======

-> Let remember the function:

  object ProfileService {
    def getFullProfile(username: String): EitherT[Future, ServiceError, FullProfile] = {
      val userE = OptionT(UserRepo.findUser(username))
        .toRight[ServiceError](UserNotFound(username))

      val profileE = OptionT(ProfileRepo.findProfile(username))
        .toRight[ServiceError](ProfileNotFound(username))

      for {
        user <- userE
        profile <- profileE
      } yield FullProfile(user, profile)
    }
  }

-> It seems that we are duplicating the variables (first val userE and then again user <- userE) , but in reality, each one has its own purpose .

-> What is happening with userE and profileE ?
  -> Repositories:
     - UserRepo.findUser(username) // => Future[Option[User]]
     - ProfileRepo.findProfile(username) // => Future[Option[Profile]]

     -> These are asynchronous functions : execute the code y returns a Future that eventually will contain an Option .
     -> At this point, we only have 2 Promises of optional results.

  -> Convert Future[Option[A]] => OptionT[Future, A]
     - OptionT(UserRepo.findUser(username))

     -> This wraps the Future[Option[A]] in a monadic context OptionT that allows us work with A value in a direct way, but without loose the info of Future and the Option .
     -> Behind the scenes :
        - OptionT(Future(Some(User("alice", ...))))

  -> Convert OptionT -> EitherT (for error handling)
     - .toRight[ServiceError](UserNotFound(username))
     -> Us we said before, this transforms OptionT[Future, A] into EitherT[Future, ServiceError, A] .
     -> The OptionT handles the missing values (None) , but we decide transform that None into a specific semantic error (UserNotFound) .
     -> With this, if the user exists : Right(user) ; if not : Left(UserNotFound(...))

   -> Save in val userE
      -> The result of that transformation is saved : val userE: EitherT[Future, ServiceError, User] .
      -> At this point, anything has been executed. In Scala, specially on Future, the execution occurs when something "subscribes" to the Future .
      -> For example, when we doo .value or .onComplete .

   -> What happens inside for-comprehension ?
      for {
        user <- userE
        profile <- profileE
      } yield FullProfile(user, profile)

      -> This block do not execute the operations immediately , it creates a monadic composition of operations.
      -> First, it tries to unwrap userE :
         - If userE is a Left(error) , the for cuts immediately and returns that Left .
         - If is Right(user) , it continues with the next step .
      -> Then , it unwraps profileE in the same way .
      -> Finally, it any error is thrown , it applies the final expression "yield FullProfile(user, profile)", and it wraps it inside a Right() .
      -> Behind the scenes, Cats transforms this into a chain of transformations of Future and Either that we do not compose manually .

-> When occurs the real asynchronous execution ?
   -> Anything of these blocks the main thread. Our repositories return Future[...] , and in Scala, Future it is executed using an ExecutionContext (by default, a thread pool) .
   -> So :
      - UserRepo.FindUser throws an asynchronous task .
      - ProfileRepo.findProfile throws another one .
      - Cats combine them logically , but the real execution occurs inside that Futures .
   -> When we call :
      val result = ProfileService.getFullProfile("alice").value
      result.onComplete { ... }
   -> The operations are executed, and the Future of .value returns : Future[Either[ServiceError, FullProfile]] .
   -> The asynchronicity is managed by the Future, the presence/absence by the OptionT, and the error propagation by EitherT .

* */

/* ====== When Future is evaluated =======
-> Future in Scala is eager, not lazy .
-> This is very important, in Scala the Future are executed when they are created, not when they are used .
-> For example, this line : val f = Future { println("Running") } , it prints Running in that instant moment, without need of do f.onComplete, await, etc .

-> So every time we write : UserRepo.findUser(username) , the block inside that Future {...} starts to been executed immediately.

-> So , in our service, when the Future is running ?
  -> Exactly at the moment que call UserRepo.findUser or ProfileRepo.findProfile .
  -> When we call "val userE = OptionT(UserRepo.findUser(username))" , in that moment, the Repo creates a Future{...} and its code starts to execute behind (in another thread) .

-> What does OptionT and EitherT with this ?
  -> OptionT and EitherT do not execute anything additional , they only wraps the Future that is already executing.
  -> This means , when we do : OptionT(UserRepo.findUser(username)) , we are only putting the Future[Option[A]] (that is already running) inside a more convenient structure.
  -> EitherT does the same: do not execute anything new, only transforms the results when the Future ends .

-> And the for-comprehension ?
  -> The for-comprehension also do not execute the Future , that Futures are already been executing outside when they were created .
  -> The for only constructs a sequence or chain of transformations over the future results .
  -> This code :
      for {
        user <- userE
        profile <- profileE
      } yield FullProfile(user, profile)

     Is equivalent to :
      userE.flatMap(user =>
        profileE.map(profile => FullProfile(user, profile))
      )
  -> Here, both Futures (findUser and findProfile) are already running concurrently .
  -> EitherT wait they finish in an asynchronous way .
  -> When userE ends , it tries to unwrap it.
  -> Then , it applies the .flatMap and .map over the future results.

-> So the real point of execution which is ?
  -> The execution of the block of code occurs when the exactly Future expression is created :
      val f = Future {
        println("This runs now!")  // <-- This is already executing
        42
      }
  -> In our case :
      OptionT(UserRepo.findUser(username))
  -> UserRepo.findUser already executed its block inside the Future .

-> When we obtained the result ?
  -> The function getFullProfile returns a EitherT[Future, ServiceError, FullProfile].
  -> This does not block or wait anything already, is only a description of the asynchronous flow .
  -> When someone do :
      val resultF: Future[Either[ServiceError, FullProfile]] =
        ProfileService.getFullProfile("alice").value
  -> There is only obtaining the Future that is already executing and will finish when bot repositories finish their operations .
  -> We can subscribe to listen that moment using .onComplete :
      resultF.onComplete {
        case Success(Right(profile)) => println(s"Got profile: $profile")
        case Success(Left(error))    => println(s"Error: ${error.message}")
        case Failure(ex)             => println(s"System failure: ${ex.getMessage}")
      }

-> Summary
  val userE = OptionT(UserRepo.findUser(username))
                  │
                  ├──> creates Future {...}  // Execution starts immediately here
                  │
  val profileE = OptionT(ProfileRepo.findProfile(username))
                    ├──> creates another Future {...}
                    │
  for { ... } yield ... // Builds the logic of composition

-> While all this, both Futures are already been executed background in the thread pool . 
-> When they finish, EitherT compose that results with the for . 
* */

