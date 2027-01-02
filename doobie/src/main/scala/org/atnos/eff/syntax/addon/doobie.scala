package org.atnos.eff.syntax.addon

import cats.effect.kernel.MonadCancelThrow
import org.atnos.eff.*
import org.atnos.eff.addon.doobie.*
import org.typelevel.doobie.Transactor
import org.typelevel.doobie.free.connection.ConnectionIO

trait doobie {

  given doobieExtension: AnyRef with {
    extension [R, A](e: Eff[R, A]) {
      def runConnectionIO[F[_], U](
        t: Transactor[F]
      )(using Member.Aux[ConnectionIO, R, U], MemberInOut[F, U], MonadCancelThrow[F]): Eff[U, A] = {
        DoobieConnectionIOInterpretation.runConnectionIO[R, U, F, A](e)(t)
      }
    }
  }

}

object doobie extends doobie
