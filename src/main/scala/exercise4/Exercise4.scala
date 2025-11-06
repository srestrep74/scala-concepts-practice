/* ==== PROBLEM : Async file processing pipeline =======

Goal:
-> Simulate a file ingestion and processing pipeline where you :
  - Read a file async
  - Validates its content
  - Transform it
  - Save the result (mocked)
  - Handle errors cleanly with EitherT
  - Combine multiple async steps using Future
*/

package exercise4


import cats.data.EitherT

import scala.concurrent.Future
import scala.concurrent.ExecutionContext.Implicits.global
import scala.util.{Failure, Success}

// 1. Errors hierarchy
sealed trait PipelineError {
  def message: String
}

case class FileNotFound(path: String) extends PipelineError {
  override def message = s"File not found: $path"
}

case class InvalidFormat(reason: String) extends PipelineError {
  override def message = s"Invalid Format: $reason"
}

case class SaveFailure(reason: String) extends PipelineError {
  override def message = s"Failed to save processed data: $reason"
}

case class SystemFailure(reason: String) extends PipelineError {
  override def message = s"Unexpected failure: $reason"
}

// 2. Models
case class RawFile(path: String, content: String)
case class ProcessedData(lineCount: Int, words: Int)

// 3. Fake asynchronous services : Each emulates I/O processing, or persistence latency
object FileReader {
  def readFile(path: String): Future[Either[PipelineError, RawFile]] = Future {
    if (path.endsWith(".txt")) Right(RawFile(path, "hello world\nthis is scala\nfunctional programming"))
    else Left(FileNotFound(path))
  }
}

object Validator {
  def validate(raw: RawFile): Either[PipelineError, RawFile] = {
    if (raw.content.nonEmpty && raw.content.contains("scala")) Right(raw)
    else Left(InvalidFormat("missing keyword 'scala'"))
  }
}

object Processor {
  def process(raw: RawFile): Future[ProcessedData] = Future {
    val lines = raw.content.split("\n").length
    val words = raw.content.split("\\s+").length

    ProcessedData(lines, words)
  }
}

object Storage {
  def save(data: ProcessedData): Future[Either[PipelineError, String]] = Future {
    if (data.words > 3) Right(s"saved-${System.currentTimeMillis()}")
    else Left(SaveFailure("too few words"))
  }
}

// 4. PipelineService
object PipelineService {
  def runPipeline(path: String): EitherT[Future, PipelineError, String] = {
    for {
      rawFile <- EitherT(FileReader.readFile(path))
      validated <- EitherT.fromEither[Future](Validator.validate(rawFile))
      processed <- EitherT.right[PipelineError](Processor.process(validated))
      saved <- EitherT(Storage.save(processed))
    } yield saved
  }
}

object Main extends App {
  val tests = Seq(
    "data.txt", // success
    "data.csv", // file not found
    "empty.txt" // success
  )

  tests.foreach { path =>
    println(s"\nRunning pipeline for $path")
    val future = PipelineService.runPipeline(path).value // Each iteration throws a new Future without waiting others. Each file starts mostly at the same time in different threads.

    future.onComplete {
      case Success(Right(id)) => println(s"Success: saved with id=$id")
      case Success(Left(err)) => println(s"Error: ${err.message}")
      case Failure(ex) => println(s"Unexpected: ${ex.getMessage}")
    }

    // NOTE: To understand what onComplete does, see the section behind .
  }
}

/* ==== What does onComplete do ? =======

-> What is onComplete ?
  -> Signature: def onComplete[U](f: Try[T] => U)(implicit executor: ExecutionService): Unit
  -> This means: Execute the "f" function when the Future completes (success or failure) .
  -> onComplete register a callback (a function that will be executed later that the Future ends) .

-> Parameters
  -> f: Try[T] => U
    -> f is a function that receives a Try[T] .
    -> Try[T] represents the result of the Future :
      -> Success(value) -> if the Future finishes successfully
      -> Failure(exception) -> if the Future fails with an exception
    -> This is way, we normally see :
        future.onComplete {
          case Success(value) => println(s"Success: $value")
          case Failure(ex)    => println(s"Error: ${ex.getMessage}")
        }

  -> (implicit executor: ExecutionContext)
    -> The ExecutionContext defines where and how the callback is going to be executed .
    -> Think of it like a thread pool .
    -> When we do:
      import scala.concurrent.ExecutionContext.Implicits.global
      -> We are saying : Execute my callbacks in the global thread pool by default .

-> What occurs step by step
  1. Creates a Future:
      val f = Future {
        Thread.sleep(500)
        42
      }

  2. Register a callback
      f.onComplete {
        case Success(value) => println(s"Got: $value")
        case Failure(ex)    => println(s"Error: $ex")
      }

  3. The callback is not executing yet. The Future runs in another thread .
  4. When the Future ends, the callback is scheduled to be executed in the ExecutionContext .
  5. If the Future has finished before registering onComplete , Scala executes it immediately or very early, depending on the scheduler context .

-> What returns ?
  -> onComplete returns Unit , this means, do not produce any value .
  -> This is why, it is used for secondary effects (prints, logging or dispatch another action) , not for transforming values .
  -> If you want transform values, use .map, .flatmap, .transform .

-> So , the asynchronous part is on the Future or in the callback ?
  -> The answer is: The asynchronicity occurs in the Future, not in the callback.
  -> But the callback (onComplete) , its executed asynchronously as consequence that the Future also do it .

  -> The async born in the Future. When we do :
      val f = Future {
        println("Running async computation...")
        Thread.sleep(1000)
        42
      }
    -> In that moment , the block inside Future {...} its executed in another thread , determined by the ExecutionContext.
    -> So, the main thread is still running , and the Futures block, is executed behind scenes concurrently (in another thread) .

  -> The callback (onComplete) only reacts to this. Then we do :
      f.onComplete {
        case Success(v) => println(s"Result = $v")
        case Failure(e) => println(s"Error = ${e.getMessage}")
      }
    -> This callback do not create new async . What it does , is to register an observer to the Future to tell him :
        "When you have finished (good or wrong), execute this function" .
    -> The Future has the responsibility that when it completes , scheduled the callback so that it can be executed in the same ExecutionContext .
    -> So the onComplete, do not launch another thread, it only is scheduled to run when the Future is finished .
* */