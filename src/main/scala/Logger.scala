
import java.nio.file.{Files, Paths, StandardOpenOption}
import java.time.LocalDateTime
import java.time.format.DateTimeFormatter
import scala.util.Try

trait Logger:
  def info(message: String): IO[Unit]
  def warn(message: String): IO[Unit]
  def error(message: String): IO[Unit]

class FileLogger(logPath: String) extends Logger:

  private val formatter =
    DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss")

  def info(message: String): IO[Unit] =
    write("INFO", message)

  def warn(message: String): IO[Unit] =
    write("WARN", message)

  def error(message: String): IO[Unit] =
    write("ERROR", message)

  private def write(level: String, message: String): IO[Unit] =
    IO {
      val timestamp = LocalDateTime.now().format(formatter)
      val line = s"[$timestamp] [$level] $message\n"
      val path = Paths.get(logPath)

      Try {
        Option(path.getParent).foreach(Files.createDirectories(_))
        Files.writeString(
          path,
          line,
          StandardOpenOption.CREATE,
          StandardOpenOption.APPEND
        )
      }.failed.foreach { e =>
        System.err.println(s"Не удалось записать в лог: ${e.getMessage}")
      }
    }
