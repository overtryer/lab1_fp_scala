object App:

  def run(config: AppConfig, logger: Logger, ui: Ui): Unit =
    val scanner = new Scanner(config.hashAlgorithm)
    val ctx = AppContext(config, logger, ui, new ZipStorageService, scanner)

    val handlers: Map[Command, CommandHandler] = Map(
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

    var state: AppState = AppState.NoStorage
    var running = true

    while running do
      printMenu(ui).unsafeRunSync()

      ui.readLine().unsafeRunSync() match
        case None =>
          running = false

        case Some(line) =>
          Command.parse(line) match
            case Left(err) =>
              val msg = ParseErrorRender.render(err)

              ui.println(msg).unsafeRunSync()
              logger.warn(s"Некорректный ввод: $msg").unsafeRunSync()

            case Right(Command.Exit) =>
              ui.println("До свидания.").unsafeRunSync()
              running = false

            case Right(cmd) =>
              state = handleCommand(cmd, state, ctx, handlers)
                .unsafeRunSync()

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

  def printMenu(ui: Ui): IO[Unit] =
    ui.println()
      .flatMap(_ => ui.println("=== Меню ==="))
      .flatMap { _ =>
        Command.menuItems.zipWithIndex.foldLeft(IO(())) {
          case (acc, (cmd, i)) =>
            acc.flatMap { _ =>
              ui.println(f"${i + 1}%2d. ${cmd.title}")
            }
        }
      }
      .flatMap { _ =>
        ui.println(f"${Command.exitNumber}%2d. ${Command.Exit.title}")
      }
      .flatMap { _ =>
        ui.print("Выберите пункт: ")
      }