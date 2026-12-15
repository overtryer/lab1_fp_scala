class ScanHandler extends CommandHandler:

  def execute(state: AppState, ctx: AppContext): IO[AppState] =
    state match
      case AppState.Opened(session) =>
        if session.sources.isEmpty then
          ctx.ui.println("Сначала добавьте источники.")
            .map(_ => state)
        else
          ctx.ui.println("Сканирование...")
            .flatMap { _ =>
              ctx.logger.info("Начало сканирования изменений")
                .flatMap { _ =>
                  IO {
                    BusinessLogic.scan(session, ctx.scanner)
                  }
                }
            }
            .flatMap { report =>
              BusinessLogic.scanLines(report)
                .foldLeft(IO(())) { (acc, line) =>
                  acc.flatMap(_ => ctx.ui.println(line))
                }
                .flatMap { _ =>
                  val logAction =
                    if report.stats.isEmpty && report.problems.isEmpty then
                      ctx.logger.info("Сканирование завершено. Изменений нет.")
                    else
                      ctx.logger.info(
                        s"Сканирование завершено. Изменения: +${report.stats.added}, ~${report.stats.modified}, -${report.stats.removed}, пер.: ${report.stats.renamed}"
                      )

                  logAction.map(_ => state)
                }
            }

      case AppState.NoStorage =>
        ctx.ui.println("Сначала откройте или создайте хранилище.")
          .flatMap { _ =>
            ctx.logger.warn("Команда отклонена: хранилище не открыто")
              .map(_ => state)
          }