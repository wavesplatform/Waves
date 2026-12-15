package com.wavesplatform.crypto

import com.typesafe.scalalogging.StrictLogging
import org.conscrypt.Conscrypt

import java.security.{Security, Signature}

object Provider extends StrictLogging {
  val name: String = {
    val conscrypt = Conscrypt.newProvider
    Security.addProvider(conscrypt)
    Signature.getInstance("SHA256WithECDSA", conscrypt.getName)
    logger.info("Using Conscrypt provider")
    conscrypt.getName
  }
}
