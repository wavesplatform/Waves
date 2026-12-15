package com.wavesplatform.lang.v1.evaluator.ctx.impl.crypto

enum MlDsa(val level: Int, val publicKeySize: Int, val signatureSize: Int) {
  case MlDsa44 extends MlDsa(44, 1312, 2420)
  case MlDsa65 extends MlDsa(65, 1952, 3309)
  case MlDsa87 extends MlDsa(87, 2592, 4627)
}
