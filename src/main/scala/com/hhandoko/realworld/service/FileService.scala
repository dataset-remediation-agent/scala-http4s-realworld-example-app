package com.hhandoko.realworld.service

import java.nio.file.{Files, Paths}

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
          // Profile image reads are restricted to the application's media directory.
          val base = Paths.get("media").toRealPath()
          val path = Paths.get(filePath).toRealPath()
          if (path == base || !path.startsWith(base)) {
            throw new java.nio.file.AccessDeniedException("Image path is outside the media directory")
          }
          Files.readAllBytes(path)
        }
      }

      override def sleep(millis: Long): F[Unit] = {
        Sync[F].delay {
          // Bound how long a request can hold a worker in the synchronous ZIO runner.
          val maxSleepMillis = 100L
          val duration = Duration.fromMillis(millis.max(0L).min(maxSleepMillis))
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
