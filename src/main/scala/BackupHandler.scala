class BackupHandler extends CommandHandler:

  def execute(state: AppState, ctx: AppContext): IO[AppState] =
    state match
      case AppState.Opened(session) =>
        if session.sources.isEmpty then
          ctx.ui.println("Нет источников.")
            .map(_ => state)
        else
          ctx.ui.println("Сканирование перед копированием...")
            .flatMap { _ =>
              ctx.logger.info("Начало резервного копирования")
            }
            .flatMap { _ =>
              IO {
                val result = ctx.scanner.scan(session.sources)
                val changes = Differ.diff(session.manifest, result, session.sources)
                val stats = ChangeStats.from(changes)
                (result, changes, stats)
              }
            }
            .flatMap { case (result, changes, stats) =>
              if stats.isEmpty && result.problems.isEmpty then
                ctx.ui.println("Нет новых данных для сохранения.")
                  .flatMap { _ =>
                    ctx.logger.info("Копирование отменено. Нет изменений.")
                  }
                  .map(_ => state)
              else
                ctx.ui.println(
                    s"Обнаружено: +${stats.added}, ~${stats.modified}, -${stats.removed}, пер.: ${stats.renamed}"
                  )
                  .flatMap { _ =>
                    IO {
                      BusinessLogic.getUsableSpace(session.storageFile)
                    }
                  }
                  .flatMap {
                    case Left(err) =>
                      ctx.ui.println(s"Ошибка проверки свободного места: ${err.message}")
                        .flatMap { _ =>
                          ctx.logger.error(
                            s"Ошибка проверки свободного места: ${err.message}"
                          )
                        }
                        .map(_ => state)

                    case Right(usableSpace) if stats.newBytes > usableSpace =>
                      ctx.ui.println("Недостаточно свободного места на диске.")
                        .flatMap { _ =>
                          ctx.logger.error(
                            "Ошибка копирования: недостаточно места на диске"
                          )
                        }
                        .map(_ => state)

                    case Right(_) =>
                      val confirmationIO =
                        if ctx.config.confirmBeforeBackup then
                          ctx.ui.print("Продолжить? (y/n): ")
                            .flatMap(_ => ctx.ui.readLineTrimmed())
                            .flatMap { answer =>
                              if answer.toLowerCase == "y" then
                                IO(true)
                              else
                                ctx.logger.info(
                                  "Копирование отменено пользователем"
                                ).map(_ => false)
                            }
                        else
                          IO(true)

                      confirmationIO.flatMap {
                        case false =>
                          IO(state)

                        case true =>
                          IO {
                            BusinessLogic.planBackup(
                              session,
                              changes,
                              result.problems
                            )
                          }
                            .flatMap { plan =>
                              ctx.ui.println("Запись данных...")
                                .flatMap { _ =>
                                  IO {
                                    ctx.storage.saveSession(
                                      plan.newSession,
                                      plan.filesToAdd,
                                      session.key,
                                      ctx.config
                                    )
                                  }
                                }
                                .flatMap {
                                  case Right(_) =>
                                    val successCount =
                                      plan.stats.added +
                                        plan.stats.modified +
                                        plan.stats.renamed

                                    val failCount = result.problems.size

                                    ctx.ui.println(
                                        s"Резервное копирование завершено. Версия: ${plan.newSession.manifest.version.value}"
                                      )
                                      .flatMap { _ =>
                                        ctx.logger.info(
                                          s"Копирование завершено. Версия: ${plan.newSession.manifest.version.value}. Успешно: $successCount, Проблемных: $failCount"
                                        )
                                      }
                                      .map(_ => AppState.Opened(plan.newSession))

                                  case Left(err) =>
                                    ctx.ui.println(s"Ошибка записи: ${err.message}")
                                      .flatMap { _ =>
                                        ctx.logger.error(
                                          s"Ошибка копирования: ${err.message}"
                                        )
                                      }
                                      .map(_ => state)
                                }
                            }
                      }
                  }
            }

      case AppState.NoStorage =>
        ctx.ui.println("Сначала откройте или создайте хранилище.")
          .flatMap { _ =>
            ctx.logger.warn("Команда отклонена: хранилище не открыто")
          }
          .map(_ => state)