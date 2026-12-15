trait Ui:
  def print(s: String): IO[Unit]
  def println(s: String = ""): IO[Unit]
  def readLine(): IO[Option[String]]
  def readLineTrimmed(): IO[String] = readLine().map(_.getOrElse("").trim)

class ConsoleUi extends Ui:
  
  def print(s: String): IO[Unit] = 
    IO(scala.Console.print(s))
    
  def println(s: String = ""): IO[Unit] = 
    IO(scala.Console.println(s))
    
  def readLine(): IO[Option[String]] = 
    IO(Option(scala.io.StdIn.readLine()))