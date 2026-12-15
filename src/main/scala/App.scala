object App:

  def run(config: AppConfig, logger: Logger, ui: Ui): Unit =
    val scanner = new Scanner(config.hashAlgorithm)
    val ctx = AppContext(config, logger, ui, new ZipStorageService, scanner)

    val handlers = createHandlers

    var state: AppState = AppState.NoStorage
    var running = true

    while running do
      printMenu(ui).unsafeRunSync()

      val input = ui.readLine().unsafeRunSync()
      val (updatedState, continue) =
        processInput(input, state, ctx, handlers).unsafeRunSync()

      state = updatedState
      running = continue

  private def handleCommand(
                             cmd: Command,
                             state: AppState,
                             ctx: AppContext,
                             handlers: Map[Command, CommandHandler]
                           ): IO[AppState] =
    handlers.get(cmd) match
      case Some(handler) =>
        handler.execute(state, ctx)

      case None =>
        ctx.ui.println("Команда не реализована.")
          .flatMap { _ =>
            ctx.logger.warn("Команда не реализована")
          }
          .map(_ => state)

  private def printMenuItems(ui: Ui): IO[Unit] =
    Command.menuItems.zipWithIndex.foldLeft(IO(())) {
      case (acc, (cmd, i)) =>
        acc.flatMap { _ =>
          ui.println(f"${i + 1}%2d. ${cmd.title}")
        }
    }

  def printMenu(ui: Ui): IO[Unit] =
    for
      _ <- ui.println()
      _ <- ui.println("=== Меню ===")
      _ <- printMenuItems(ui)
      _ <- ui.println(
        f"${Command.exitNumber}%2d. ${Command.Exit.title}"
      )
      _ <- ui.print("Выберите пункт: ")
    yield ()

  private def createHandlers: Map[Command, CommandHandler] =
    Map(
      Command.Info -> new InfoHandler,
      Command.Versions -> new VersionsHandler,
      Command.Scan -> new ScanHandler,
      Command.Reload -> new ReloadHandler,
      Command.Sources -> new SourcesHandler,
      Command.Open -> new OpenHandler,
      Command.Create -> new CreateHandler,
      Command.Verify -> new VerifyHandler,
      Command.Restore -> new RestoreHandler,
      Command.Backup -> new BackupHandler
    )

  private def uiMessage(
                         ctx: AppContext,
                         message: String
                       ): Unit =
    ctx.ui.println(message).unsafeRunSync()
    ctx.logger.warn(s"Некорректный ввод: $message").unsafeRunSync()

  private def processInput(
                            input: Option[String],
                            state: AppState,
                            ctx: AppContext,
                            handlers: Map[Command, CommandHandler]
                          ): IO[(AppState, Boolean)] =
    input match
      case None =>
        IO((state, false))

      case Some(line) =>
        Command.parse(line) match
          case Left(err) =>
            val msg = ParseErrorRender.render(err)

            for
              _ <- ctx.ui.println(msg)
              _ <- ctx.logger.warn(s"Некорректный ввод: $msg")
            yield (state, true)

          case Right(Command.Exit) =>
            ctx.ui.println("До свидания.")
              .map(_ => (state, false))

          case Right(cmd) =>
            handleCommand(cmd, state, ctx, handlers)
              .map(updatedState => (updatedState, true))