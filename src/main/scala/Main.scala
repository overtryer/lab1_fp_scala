import java.nio.file.Paths

@main def run(): Unit =
  val ui = new ConsoleUi()
  val configPath = Paths.get("src/main/scala/config.json")

  ConfigLoader.load(configPath) match
    case Right(config) =>
      val logger: Logger = new FileLogger(config.logFile)

      logger.info("Приложение запущено").unsafeRunSync()
      logger.info("Конфигурация загружена успешно").unsafeRunSync()

      ui.println("Конфиг загружен.").unsafeRunSync()
      ui.println(s"Логи пишутся в: ${config.logFile}").unsafeRunSync()
      ui.println(s"Алгоритм хеширования: ${config.hashAlgorithm}").unsafeRunSync()
      ui.println("==============================================\n").unsafeRunSync()

      App.run(config, logger, ui)

      logger.info("Приложение завершило работу").unsafeRunSync()

    case Left(error) =>
      ui.println(s"Ошибка конфига: ${error.message}").unsafeRunSync()
