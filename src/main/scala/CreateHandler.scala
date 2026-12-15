import java.nio.file.Paths
import java.nio.file.Path
import scala.jdk.CollectionConverters.*
import javax.crypto.spec.SecretKeySpec

class CreateHandler extends CommandHandler:

  def execute(state: AppState, ctx: AppContext): IO[AppState] =
    ctx.logger.info("Начало создания хранилища")
      .flatMap { _ =>
        IO {
          java.nio.file.FileSystems.getDefault.getRootDirectories.asScala.toList
        }
      }
      .flatMap { roots =>
        ctx.ui.println("Доступные устройства:")
          .flatMap { _ =>
            roots.zipWithIndex.foldLeft(IO(())) {
              case (acc, (root, idx)) =>
                acc.flatMap { _ =>
                  ctx.ui.println(s"  ${idx + 1}. $root")
                }
            }
          }
          .flatMap { _ =>
            ctx.ui.print("Выберите устройство (номер): ")
          }
          .flatMap { _ =>
            ctx.ui.readLineTrimmed()
          }
          .flatMap { driveInput =>
            val driveIdx = driveInput.toIntOption.getOrElse(0) - 1

            if driveIdx < 0 || driveIdx >= roots.size then
              ctx.ui.println("Неверный выбор устройства.")
                .map(_ => state)
            else
              val selectedRoot = roots(driveIdx)

              ctx.ui.println("Введите имя файла хранилища (например, backup.store):")
                .flatMap(_ => ctx.ui.readLineTrimmed())
                .flatMap { fileName =>
                  if fileName.isEmpty then
                    IO(state)
                  else
                    val path = selectedRoot.resolve(fileName)

                    ctx.ui.println("Введите название хранилища:")
                      .flatMap(_ => ctx.ui.readLineTrimmed())
                      .flatMap { storeName =>
                        if storeName.isEmpty then
                          IO(state)
                        else
                          createWithOptions(
                            state,
                            ctx,
                            path,
                            storeName
                          )
                      }
                }
          }
      }

  private def createWithOptions(
                                 state: AppState,
                                 ctx: AppContext,
                                 path: Path,
                                 storeName: String
                               ): IO[AppState] =
    ctx.ui.println("Использовать шифрование? (y/n):")
      .flatMap(_ => ctx.ui.readLineTrimmed())
      .flatMap { encryptionInput =>
        val isEncrypted = encryptionInput.toLowerCase == "y"

        if !isEncrypted then
          createWithSources(state, ctx, path, storeName, false, None)
        else
          ctx.ui.println("Способ хранения ключа: 1 - в файл, 2 - показать пользователю")
            .flatMap(_ => ctx.ui.readLineTrimmed())
            .flatMap { choice =>
              IO {
                val keyStr = Crypto.generateKey()
                val keyOpt = Crypto.parseKey(keyStr.value).toOption
                (choice, keyStr, keyOpt)
              }
                .flatMap { case (keyChoice, keyStr, keyOpt) =>
                  if keyChoice == "1" then
                    val keyDir = Paths.get(ctx.config.keyDirectory)

                    IO {
                      BusinessLogic.saveKeyToFile(
                        keyDir,
                        s"${path.getFileName}.key",
                        keyStr.value
                      )
                    }
                      .flatMap {
                        case Right(keyFile) =>
                          ctx.ui.println(s"Ключ сохранен в: ${keyFile.toAbsolutePath}")
                            .flatMap { _ =>
                              ctx.logger.info(
                                s"Ключ шифрования сохранен в файл: $keyFile"
                              )
                            }
                            .flatMap { _ =>
                              createWithSources(
                                state,
                                ctx,
                                path,
                                storeName,
                                true,
                                keyOpt
                              )
                            }

                        case Left(err) =>
                          ctx.ui.println(s"Ошибка сохранения ключа: ${err.message}")
                            .flatMap { _ =>
                              ctx.logger.error(
                                s"Не удалось сохранить ключ: ${err.message}"
                              )
                            }
                            .map(_ => state)
                      }
                  else
                    ctx.ui.println(s"КЛЮЧ: ${keyStr.value}")
                      .flatMap(_ => ctx.ui.println("Подтвердите, что ключ сохранен (y):"))
                      .flatMap(_ => ctx.ui.readLineTrimmed())
                      .flatMap { confirmation =>
                        if confirmation.toLowerCase != "y" then
                          ctx.logger.info("Создание хранилища отменено пользователем")
                            .map(_ => state)
                        else
                          createWithSources(
                            state,
                            ctx,
                            path,
                            storeName,
                            true,
                            keyOpt
                          )
                      }
                }
            }
      }

  private def collectSources(
                              ctx: AppContext,
                              sourcesList: List[Source]
                            ): IO[List[Source]] =
    ctx.ui.print(s"Путь к источнику ${sourcesList.size + 1}: ")
      .flatMap(_ => ctx.ui.readLineTrimmed())
      .flatMap { p =>
        if p.isEmpty then
          IO(sourcesList)
        else
          IO {
            val newId = SourceId(
              sourcesList.map(_.id.value).maxOption.getOrElse(0L) + 1L
            )
            sourcesList :+ Source(newId, Paths.get(p))
          }
            .flatMap { updatedSources =>
              collectSources(ctx, updatedSources)
            }
      }

  private def createWithSources(
                                 state: AppState,
                                 ctx: AppContext,
                                 path: Path,
                                 storeName: String,
                                 isEncrypted: Boolean,
                                 keyOpt: Option[SecretKeySpec]
                               ): IO[AppState] =
    ctx.ui.println(
        "Добавьте первоначальные источники (пути к папкам). Оставьте пустым для завершения:"
      )
      .flatMap { _ =>
        collectSources(ctx, List.empty)
      }
      .flatMap { sourcesList =>
        IO {
          BusinessLogic.createStorage(
            ctx.storage,
            path,
            storeName,
            isEncrypted,
            sourcesList,
            keyOpt
          )
        }
          .flatMap {
            case Right(newSession) =>
              ctx.ui.println(s"Хранилище создано по пути: ${path.toAbsolutePath}")
                .flatMap { _ =>
                  ctx.logger.info(
                    s"Создано хранилище: $path, Источников: ${sourcesList.size}, Шифрование: $isEncrypted"
                  )
                }
                .map(_ => AppState.Opened(newSession))

            case Left(err) =>
              ctx.ui.println(s"Ошибка: ${err.message}")
                .flatMap { _ =>
                  ctx.logger.error(s"Ошибка создания хранилища: ${err.message}")
                }
                .map(_ => state)
          }
      }
