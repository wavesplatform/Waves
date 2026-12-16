package com.wavesplatform.api.common.lease

import com.google.common.collect.AbstractIterator
import com.wavesplatform.common.state.ByteStr
import com.wavesplatform.database
import com.wavesplatform.database.{AddressId, ReadOnlyDB, Keys, RDB}
import com.wavesplatform.state.{Height, LeaseDetails}

private class LeaseByAddressIterator(resource: ReadOnlyDB, apiHandle: RDB.CF.Api.Handle, addressId: AddressId)
    extends AbstractIterator[Seq[(ByteStr, LeaseDetails)]] {
  resource.withPrefixIterator(_.seekForPrev(Keys.addressLeaseSeq(addressId, Height(Int.MaxValue), apiHandle).keyBytes))(())

  final override def computeNext(): Seq[(ByteStr, LeaseDetails)] =
    resource.withPrefixIterator { iterator =>
      if (iterator.isValid) {
        val details = for {
          id      <- database.readLeaseIdSeq(iterator.value())
          details <- database.loadLease(resource, id) if details.isActive
        } yield (id, details)
        iterator.prev()
        details
      } else endOfData()
    }(endOfData())
}
