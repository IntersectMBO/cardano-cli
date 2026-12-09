{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Cardano.CLI.EraBased.Transaction.Internal.TxOut
  ( toTxOutInEra
  )
where

import Cardano.Api
import Cardano.Api.Experimental (obtainCommonConstraints)
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.Tx qualified as Exp
import Cardano.Api.Ledger qualified as L

import Cardano.CLI.Compatible.Exception
import Cardano.CLI.Compatible.Transaction.TxOut
import Cardano.CLI.Type.Common
import Cardano.Ledger.Hashes (DataHash)

import Data.Map.Strict qualified as Map

toTxOutInEra
  :: forall era e
   . Exp.IsEra era
  => TxOutAnyEra
  -> CIO e (Exp.TxOut (Exp.LedgerEra era), Map.Map DataHash (L.Data (Exp.LedgerEra era)))
toTxOutInEra (TxOutAnyEra addr' val' mDatumHash refScriptFp) = do
  let sbe = convert (Exp.useEra @era)
      addr = anyAddressInShelleyBasedEra sbe addr'
  obtainCommonConstraints (Exp.useEra @era) $
    mkTxOut sbe addr val' mDatumHash refScriptFp
