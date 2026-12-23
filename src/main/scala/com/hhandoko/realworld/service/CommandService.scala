package com.hhandoko.realworld.service

import cats.effect.Sync

trait CommandService[F[_]] {
  def executeCommand(command: String): F[Unit]
}

object CommandService {
  def apply[F[_]: Sync]: CommandService[F] =
    new CommandService[F] {
      override def executeCommand(command: String): F[Unit] = {
        // No profile commands are approved. Ignore the optional command and continue the lookup.
        Sync[F].pure(())
      }
    }
}
