{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Cardano.CLI.EraBased.Script.Mint.Read
  ( readMintScriptWitness
  , createTxMintValue
  )
where

import Cardano.Api hiding (AnyScriptWitness)
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.AnyScriptWitness
import Cardano.Api.Experimental.Plutus qualified as Exp.Plutus
import Cardano.Api.Experimental.Tx qualified as Exp
import Cardano.Api.Ledger qualified as L

import Cardano.CLI.Compatible.Exception
import Cardano.CLI.EraBased.Script.Read.Common
import Cardano.CLI.EraBased.Script.Type
import Cardano.CLI.Read
import Cardano.CLI.Type.Common (AnySLanguage (..))
import Cardano.CLI.Type.Error.TxCmdError
import Cardano.Ledger.Core qualified as L

import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import GHC.Exts (IsList (..))

readMintScriptWitness
  :: forall era e
   . Exp.IsEra era
  => AnyMintScript -> CIO e (PolicyId, AnyScriptWitness (Exp.LedgerEra era))
readMintScriptWitness (AnyMintScriptSimpleOnDisk scriptFp) = do
  let sFp = unFile scriptFp
  s <- readFileSimpleScript sFp (Exp.useEra @era)
  let sHash :: L.ScriptHash =
        Exp.hashSimpleScript (s :: Exp.SimpleScript (Exp.LedgerEra era))
  return (fromMaryPolicyID $ L.PolicyID sHash, AnyScriptWitnessSimple $ Exp.SScript s)
readMintScriptWitness (AnyMintScriptSimpleRef refTxIn polId) =
  return (polId, AnyScriptWitnessSimple $ Exp.SReferenceScript refTxIn)
readMintScriptWitness (AnyMintScriptPlutus plutusReq) =
  case plutusReq of
    OnDiskPlutusMintingScript scriptFp redeemerFile execUnits -> do
      let plutusScriptFp = unFile scriptFp
      Exp.Plutus.AnyPlutusScript script <-
        readFilePlutusScript @_ @era plutusScriptFp
      let polId = fromMaryPolicyID . L.PolicyID $ Exp.Plutus.hashPlutusScriptInEra script
      redeemer <-
        fromExceptTCli $
          readScriptDataOrFile redeemerFile
      let pScript = Exp.Plutus.PScript script
          lang = Exp.Plutus.plutusScriptInEraSLanguage script
          sw =
            Exp.Plutus.PlutusScriptWitness
              lang
              pScript
              Exp.Plutus.NoScriptDatum
              redeemer
              execUnits
      return
        ( polId
        , AnyScriptWitnessPlutus $
            AnyPlutusMintingScriptWitness sw
        )
    ReferencePlutusMintingScript refTxIn (AnySLanguage lang) polId redeemerFile execUnits -> do
      redeemer <-
        fromExceptTCli $ readScriptDataOrFile redeemerFile
      let sw =
            Exp.Plutus.PlutusScriptWitness
              lang
              (Exp.Plutus.PReferenceScript refTxIn)
              Exp.Plutus.NoScriptDatum
              redeemer
              execUnits
      return
        ( polId
        , AnyScriptWitnessPlutus $
            AnyPlutusMintingScriptWitness
              sw
        )

-- TODO: Currently we specify the policyId with the '--mint' option on the cli
-- and we added a separate '--policy-id' parser that parses the policy id for the
-- given reference input (since we don't have the script in this case). To avoid asking
-- for the policy id twice (in the build command) we can potentially query the UTxO and
-- access the script (and therefore the policy id).
createTxMintValue
  :: (L.MultiAsset, [(PolicyId, AnyScriptWitness (Exp.LedgerEra era))])
  -> Either TxCmdError (Exp.TxMintValue (Exp.LedgerEra era))
createTxMintValue (val, scriptWitnesses) =
  if mempty == val && List.null scriptWitnesses
    then return $ Exp.TxMintValue Map.empty
    else do
      let policiesWithAssets :: Map PolicyId PolicyAssets
          policiesWithAssets = multiAssetToPolicyAssets val
          -- The set of policy ids for which we need witnesses:
          witnessesNeededSet :: Set PolicyId
          witnessesNeededSet = Map.keysSet policiesWithAssets

      let witnessesProvidedMap = fromList scriptWitnesses
          witnessesProvidedSet :: Set PolicyId
          witnessesProvidedSet = Map.keysSet witnessesProvidedMap

      -- Check not too many, nor too few:
      validateAllWitnessesProvided witnessesNeededSet witnessesProvidedSet
      validateNoUnnecessaryWitnesses witnessesNeededSet witnessesProvidedSet
      pure
        $ Exp.TxMintValue
        $ Map.intersectionWith
          (,)
          policiesWithAssets
          witnessesProvidedMap
 where
  validateAllWitnessesProvided witnessesNeeded witnessesProvided
    | null witnessesMissing = return ()
    | otherwise = Left (TxCmdPolicyIdsMissing witnessesMissing (toList witnessesProvided))
   where
    witnessesMissing = Set.elems (witnessesNeeded Set.\\ witnessesProvided)

  validateNoUnnecessaryWitnesses witnessesNeeded witnessesProvided
    | null witnessesExtra = return ()
    | otherwise = Left (TxCmdPolicyIdsExcess witnessesExtra)
   where
    witnessesExtra = Set.elems (witnessesProvided Set.\\ witnessesNeeded)
