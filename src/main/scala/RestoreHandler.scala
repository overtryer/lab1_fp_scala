import java.nio.file.{Files, Path, Paths}

class RestoreHandler extends CommandHandler:

  def execute(state: AppState, ctx: AppContext): IO[AppState] =
    state match
      case AppState.Opened(session) =>
        if session.versions.isEmpty then
          ctx.ui.println("Версий пока нет.")
            .map(_ => state)
        else
          ctx.ui.println("Доступные версии:")
            .flatMap(_ => ctx.ui.println("  0 - Последняя (текущая)"))
            .flatMap { _ =>
              session.versions.foldLeft(IO(())) {
                case (acc, v) =>
                  acc.flatMap { _ =>
                    ctx.ui.println(
                      s"  ${v.id.value.toInt} - ${v.createdAt.toString.take(19)}"
                    )
                  }
              }
            }
            .flatMap(_ => ctx.ui.print("Номер версии: "))
            .flatMap(_ => ctx.ui.readLineTrimmed())
            .flatMap { vChoice =>
              IO {
                BusinessLogic.resolveManifest(session, vChoice)
              }
                .flatMap {
                  case Left(err) =>
                    ctx.ui.println(err.message)
                      .flatMap { _ =>
                        ctx.logger.warn(s"Ошибка восстановления: ${err.message}")
                      }
                      .map(_ => state)

                  case Right(targetManifest) =>
                    ctx.ui.println("Каталог назначения:")
                      .flatMap(_ => ctx.ui.readLineTrimmed())
                      .flatMap { destInput =>
                        IO {
                          Paths.get(destInput)
                        }
                          .flatMap { destRoot =>
                            ctx.logger.info(s"Начало восстановления в $destRoot")
                              .flatMap { _ =>
                                targetManifest.files.values.foldLeft(IO((0, 0))) {
                                  case (acc, entry) =>
                                    acc.flatMap { case (restored, skipped) =>
                                      val destPath =
                                        destRoot.resolve(entry.relPath.value)

                                      IO {
                                        Files.exists(destPath) &&
                                          ctx.config.confirmBeforeRestoreOverwrite
                                      }
                                        .flatMap { existsAndConfirm =>
                                          if existsAndConfirm then
                                            ctx.ui.print(
                                                s"'${entry.relPath.value}' существует. Перезаписать? (y/n): "
                                              )
                                              .flatMap(_ => ctx.ui.readLineTrimmed())
                                              .flatMap { answer =>
                                                if answer.toLowerCase != "y" then
                                                  ctx.logger.info(
                                                    s"Восстановление пропущено: ${entry.relPath.value}"
                                                  ).map(_ => (restored, skipped + 1))
                                                else
                                                  doRestore(
                                                    session,
                                                    entry,
                                                    destPath,
                                                    restored,
                                                    skipped,
                                                    ctx
                                                  )
                                              }
                                          else
                                            doRestore(
                                              session,
                                              entry,
                                              destPath,
                                              restored,
                                              skipped,
                                              ctx
                                            )
                                        }
                                    }
                                }
                              }
                              .flatMap { case (restoredCount, skippedCount) =>
                                ctx.ui.println(
                                    s"Восстановлено: $restoredCount, Пропущено: $skippedCount"
                                  )
                                  .flatMap { _ =>
                                    ctx.logger.info(
                                      s"Восстановление завершено. Успешно: $restoredCount, Пропущено: $skippedCount"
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

  private def doRestore(
                         session: StorageSession,
                         entry: FileEntry,
                         destPath: Path,
                         restored: Int,
                         skipped: Int,
                         ctx: AppContext
                       ): IO[(Int, Int)] =
    IO {
      ctx.storage.extractFile(
        session.storageFile,
        entry.hash,
        destPath,
        session.key
      )
    }
      .flatMap {
        case Right(_) =>
          ctx.logger.info(s"Восстановлен файл: ${entry.relPath.value}")
            .map(_ => (restored + 1, skipped))

        case Left(err) =>
          ctx.ui.println(
              s"Ошибка ${entry.relPath.value}: ${err.message}"
            )
            .flatMap { _ =>
              ctx.logger.error(
                s"Не удалось восстановить ${entry.relPath.value}: ${err.message}"
              )
            }
            .map(_ => (restored, skipped + 1))
      }
