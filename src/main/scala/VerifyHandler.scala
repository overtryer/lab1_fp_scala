class VerifyHandler extends CommandHandler:

  def execute(state: AppState, ctx: AppContext): IO[AppState] =
    state match
      case AppState.Opened(session) =>
        ctx.ui.println("Проверка целостности...")
          .flatMap { _ =>
            ctx.logger.info("Начало проверки целостности")
          }
          .flatMap { _ =>
            IO {
              BusinessLogic.verifyFiles(ctx.storage, session, ctx.scanner)
            }
          }
          .flatMap { errors =>
            if errors.isEmpty then
              ctx.ui.println(
                  s"Целостность в порядке. Проверено: ${session.manifest.files.size}"
                )
                .flatMap { _ =>
                  ctx.logger.info(
                    s"Проверка целостности пройдена. Проверено: ${session.manifest.files.size}"
                  )
                }
                .map(_ => state)
            else
              IO {
                errors.foreach(ctx.ui.println)
                errors.foreach(ctx.logger.error)
              }
              errors.foldLeft(IO(())) { (acc, msg) =>
                  acc.flatMap { _ =>
                    ctx.ui.println(msg)
                      .flatMap { _ =>
                        ctx.logger.error(msg)
                      }
                  }
                }
                .flatMap { _ =>
                  ctx.ui.println(
                    s"Ошибок: ${errors.size} из ${session.manifest.files.size}"
                  )
                }
                .flatMap { _ =>
                  ctx.logger.error(
                    s"Проверка целостности завершилась с ${errors.size} ошибками"
                  )
                }
                .map(_ => state)
          }

      case AppState.NoStorage =>
        ctx.ui.println("Сначала откройте или создайте хранилище.")
          .flatMap { _ =>
            ctx.logger.warn("Команда отклонена: хранилище не открыто")
          }
          .map(_ => state)
