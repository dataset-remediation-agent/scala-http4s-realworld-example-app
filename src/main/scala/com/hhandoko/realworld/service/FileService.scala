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
          val path = Paths.get(filePath)
          //CWE-22
          //SINK 
          val mediaRoot = Paths.get("media").toRealPath()
          val resolvedPath = path.toRealPath()
          if (!resolvedPath.startsWith(mediaRoot) || resolvedPath == mediaRoot) {
            throw new java.io.IOException("Image path must refer to a file inside the media directory")
          }
          Files.readAllBytes(resolvedPath)
        }
      }

      override def sleep(millis: Long): F[Unit] = {
        Sync[F].delay {
          // Bound how long a request can hold the calling thread in unsafe.run.
          val duration = Duration.fromMillis(math.min(math.max(millis, 0L), 1000L))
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
