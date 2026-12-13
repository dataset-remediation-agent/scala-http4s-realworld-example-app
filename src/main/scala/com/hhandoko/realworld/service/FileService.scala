package com.hhandoko.realworld.service

import java.nio.file.{AccessDeniedException, Files, Paths}

import cats.effect.Sync
import zio.{Clock, Duration, Runtime, Unsafe}

trait FileService[F[_]] {
  def readFileBytes(filePath: String): F[Array[Byte]]
  def sleep(millis: Long): F[Unit]
}

object FileService {
  def apply[F[_]: Sync]: FileService[F] =
    new FileService[F] {
      override def readFileBytes(filePath: String): F[Array[Byte]] = {
        Sync[F].delay {
          // Restrict profile image reads to the application's media directory.
          val base = Paths.get("media").toRealPath()
          val path = Paths.get(filePath).toRealPath()
          if (path == base || !path.startsWith(base)) {
            throw new AccessDeniedException("Image path must resolve to a file inside the media directory")
          }
          Files.readAllBytes(path)
        }
      }

      override def sleep(millis: Long): F[Unit] = {
        Sync[F].delay {
          // Cap request-driven delays to limit how long they can hold a worker.
          val maxSleepMillis = 1000L
          val duration = Duration.fromMillis(math.min(math.max(millis, 0L), maxSleepMillis))
          Unsafe.unsafe { implicit unsafe =>
            Runtime.default.unsafe.run(
              //CWE-400
              //SINK
              Clock.sleep(duration)
            ).getOrThrowFiberFailure()
          }
        }
      }
    }
}
