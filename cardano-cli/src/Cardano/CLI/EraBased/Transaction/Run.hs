{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}

module Cardano.CLI.EraBased.Transaction.Run
  ( runTransactionCmds
  , runTransactionBuildCmd
  , runTxBuild -- For testing purposes
  , constructTxBodyContent
  , runTransactionBuildRawCmd
  , runTransactionSignCmd
  , runTransactionSubmitCmd
  , runTransactionCalculateMinFeeCmd
  , runTransactionCalculateMinValueCmd
  , runTransactionPolicyIdCmd
  , runTransactionHashScriptDataCmd
  , runTransactionTxIdCmd
  , runTransactionWitnessCmd
  , runTransactionSignWitnessCmd
  )
where

import Cardano.Api hiding
  ( mkTxCertificates
  , txId
  , validateTxIns
  , validateTxInsCollateral
  )
import Cardano.Api qualified as Api
import Cardano.Api.Byron qualified as Byron
import Cardano.Api.Compatible (addWitnesses)
import Cardano.Api.Experimental (obtainCommonConstraints)
import Cardano.Api.Experimental qualified as Exp
import Cardano.Api.Experimental.AnyScriptWitness qualified as Exp
import Cardano.Api.Experimental.Certificate (PoolId)
import Cardano.Api.Experimental.Tx qualified as Exp
import Cardano.Api.Ledger qualified as L
import Cardano.Api.Network qualified as Consensus

import Cardano.Binary qualified as CBOR
import Cardano.CLI.Compatible.Exception
import Cardano.CLI.Compatible.Transaction.TxOut (mkTxOut)
import Cardano.CLI.EraBased.Genesis.Internal.Common (readProtocolParameters)
import Cardano.CLI.EraBased.Script.Certificate.Read
import Cardano.CLI.EraBased.Script.Guard.Read
import Cardano.CLI.EraBased.Script.Guard.Type (TxGuardArguments (..), TxGuardRequirements (..))
import Cardano.CLI.EraBased.Script.Mint.Read
import Cardano.CLI.EraBased.Script.Proposal.Read
import Cardano.CLI.EraBased.Script.Read.Common
import Cardano.CLI.EraBased.Script.Spend.Read
import Cardano.CLI.EraBased.Script.Vote.Read
import Cardano.CLI.EraBased.Script.Withdrawal.Read
import Cardano.CLI.EraBased.Transaction.Command
import Cardano.CLI.EraBased.Transaction.Command qualified as Cmd
import Cardano.CLI.EraBased.Transaction.Internal.Account
import Cardano.CLI.EraBased.Transaction.Internal.HashCheck
  ( checkCertificateHashes
  , checkProposalHashes
  , checkVotingProcedureHashes
  )
import Cardano.CLI.EraBased.Transaction.Internal.ReferenceInput
import Cardano.CLI.EraBased.Transaction.Internal.TxOut
import Cardano.CLI.EraBased.Transaction.SubTransaction.Run
import Cardano.CLI.Json.Encode qualified as Json
import Cardano.CLI.LocalStateQuery (checkNodeNetworkId)
import Cardano.CLI.Orphan ()
import Cardano.CLI.Read
import Cardano.CLI.Type.Common
import Cardano.CLI.Type.Error.NodeEraMismatchError
import Cardano.CLI.Type.Error.ProtocolParamsError
import Cardano.CLI.Type.Error.TxCmdError
import Cardano.CLI.Type.Error.TxValidationError
import Cardano.CLI.Type.Output (renderScriptCostsWithScriptHashesMap)
import Cardano.Ledger.Api (allInputsTxBodyF, bodyTxL)
import Cardano.Ledger.Dijkstra.Scripts qualified as L
import Cardano.Ledger.Hashes (DataHash)

import RIO hiding (toList)

import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.ByteString qualified as Data.Bytestring
import Data.ByteString.Char8 qualified as BS
import Data.ByteString.Lazy.Char8 qualified as LBS
import Data.Data ((:~:) (..))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Data.Type.Equality (TestEquality (..))
import Data.Universe (Some)
import GHC.Exts (IsList (..))
import System.IO qualified as IO
import Vary qualified

runTransactionCmds :: Exp.IsEra era => Cmd.TransactionCmds era -> CIO e ()
runTransactionCmds = \case
  Cmd.TransactionBuildCmd args ->
    runTransactionBuildCmd args
  Cmd.TransactionBuildEstimateCmd args -> runTransactionBuildEstimateCmd args
  Cmd.TransactionBuildRawCmd args ->
    runTransactionBuildRawCmd args
  Cmd.TransactionSignCmd args -> fromExceptTCli $ runTransactionSignCmd args
  Cmd.TransactionSubmitCmd args -> runTransactionSubmitCmd args
  Cmd.TransactionCalculateMinFeeCmd args ->
    runTransactionCalculateMinFeeCmd args
  Cmd.TransactionCalculateMinValueCmd args ->
    runTransactionCalculateMinValueCmd args
  Cmd.TransactionCalculatePlutusScriptCostCmd args -> runTransactionCalculatePlutusScriptCostCmd args
  Cmd.TransactionHashScriptDataCmd args -> runTransactionHashScriptDataCmd args
  Cmd.TransactionTxIdCmd args -> runTransactionTxIdCmd args
  Cmd.TransactionPolicyIdCmd args ->
    runTransactionPolicyIdCmd args
  Cmd.TransactionWitnessCmd args -> fromExceptTCli $ runTransactionWitnessCmd args
  Cmd.TransactionSignWitnessCmd args -> fromExceptTCli $ runTransactionSignWitnessCmd args

-- ----------------------------------------------------------------------------
-- Building transactions
--

runTransactionBuildCmd
  :: forall era e
   . Exp.IsEra era
  => Cmd.TransactionBuildCmdArgs era
  -> CIO e ()
runTransactionBuildCmd
  Cmd.TransactionBuildCmdArgs
    { currentEra
    , nodeConnInfo = nodeConnInfo@LocalNodeConnectInfo{localNodeNetworkId = networkId}
    , mScriptValidity = mScriptValidity
    , mOverrideWitnesses = mOverrideWitnesses
    , txins
    , readOnlyReferenceInputs
    , guardArguments
    , txinsc
    , mReturnCollateral = mReturnColl
    , mTotalCollateral
    , txouts
    , changeAddresses
    , mMintedAssets
    , mValidityLowerBound
    , mValidityUpperBound
    , certificates
    , withdrawals
    , directDeposits
    , accountBalanceIntervals
    , startingAccountBalanceIntervals
    , metadataSchema
    , scriptFiles
    , metadataFiles
    , voteFiles
    , proposalFiles
    , includeCurrentTreasuryValue
    , mTreasuryDonation
    , isCborOutCanonical
    , buildOutputOptions
    , subTransactionFiles
    } = do
    signedSubTxs <- readSignedSubTransactions subTransactionFiles
    let subTxInputs = concatMap Exp.getSubTxInputs signedSubTxs
        subTxCertificates = case currentEra of
          Exp.ConwayEra -> []
          Exp.DijkstraEra -> concatMap Exp.getSubTxCertificates signedSubTxs
    guardRequirements <- case guardArguments of
      ConwayRequiredSignerArguments signers -> ConwayRequiredSigners <$> readConwayRequiredSigners signers
      DijkstraGuardArguments guards -> DijkstraGuards <$> readDijkstraGuards guards
    -- Reject duplicate deposits and interval assertions before any node queries.
    void $ fromEitherCli $ convertDirectDeposits directDeposits
    void
      $ fromEitherCli
      $ convertAccountBalanceIntervals accountBalanceIntervalOptionName accountBalanceIntervals
    void
      $ fromEitherCli
      $ convertAccountBalanceIntervals
        startingAccountBalanceIntervalOptionName
        startingAccountBalanceIntervals
    checkNodeNetworkId nodeConnInfo

    let eon = convert currentEra
        era' = toCardanoEra eon

    txinsAndMaybeScriptWits <-
      readSpendScriptWitnesses txins

    let spendingScriptWitnesses = map snd txinsAndMaybeScriptWits

    certFilesAndMaybeScriptWits <-
      readCertificateScriptWitnesses certificates

    -- TODO: Conway Era - How can we make this more composable?
    certsAndMaybeScriptWits
      :: [(Exp.Certificate (Exp.LedgerEra era), Exp.AnyWitness (Exp.LedgerEra era))] <-
      sequence
        [ (,mSwit)
            <$> ( fromEitherIOCli @(FileError TextEnvelopeError)
                    $ obtainCommonConstraints currentEra
                    $ readFileTextEnvelope (File certFile)
                )
        | (CertificateFile certFile, mSwit) <- certFilesAndMaybeScriptWits
        ]

    forM_ certsAndMaybeScriptWits (fromExceptTCli . checkCertificateHashes . fst)

    withdrawalsAndMaybeScriptWits <-
      mapM readWithdrawalScriptWitness withdrawals
    txMetadata <-
      readTxMetadata currentEra metadataSchema metadataFiles
    let (mintedMultiAsset, sWitFiles) = fromMaybe mempty mMintedAssets
    mintingWitnesses <-
      mapM readMintScriptWitness sWitFiles
    scripts <-
      mapM (readFileScriptInAnyLang . unFile) scriptFiles
    txAuxScripts <-
      fromEitherCli $ validateTxAuxScripts scripts

    mReturnCollateralAndDatums <-
      forM mReturnColl toTxOutInShelleyBasedEra
    let mReturnCollateral = fst <$> mReturnCollateralAndDatums
        returnCollDatums = maybe mempty snd mReturnCollateralAndDatums

    txOutsAndDatums <- mapM toTxOutInEra txouts
    let txOuts = map fst txOutsAndDatums
        supplementalDatums = mconcat (map snd txOutsAndDatums) <> returnCollDatums

    -- Conway related
    votingProceduresAndMaybeScriptWits :: [(VotingProcedures era, Exp.AnyWitness (Exp.LedgerEra era))] <-
      readVotingProceduresFiles voteFiles

    forM_ votingProceduresAndMaybeScriptWits (fromExceptTCli . checkVotingProcedureHashes . fst)

    proposals <-
      readTxGovernanceActions proposalFiles

    forM_ proposals (fromExceptTCli . checkProposalHashes . fst)

    -- Extract return addresses from proposals and check that the return address in each proposal is registered

    let returnAddrHashes =
          fromList
            [ stakeCred
            | (proposal, _) <- proposals
            , let (_, stakeCred, _) = fromProposalProcedure eon proposal
            ]
        treasuryWithdrawalAddresses =
          fromList
            [ stakeCred
            | (proposal, _) <- proposals
            , let (_, _, govAction) = fromProposalProcedure eon proposal
            , TreasuryWithdrawal withdrawalsList _ <- [govAction] -- Match on TreasuryWithdrawal action
            , (_, stakeCred, _) <- withdrawalsList -- Extract fund-receiving stake credentials
            ]
        allAddrHashes = Set.union returnAddrHashes treasuryWithdrawalAddresses

    -- the same collateral input can be used for several plutus scripts
    let filteredTxinsc = nubOrd txinsc

    let allReferenceInputs =
          getAllReferenceInputs
            spendingScriptWitnesses
            (map snd mintingWitnesses)
            (map snd certsAndMaybeScriptWits)
            (map (\(_, _, wit) -> wit) withdrawalsAndMaybeScriptWits)
            (map snd votingProceduresAndMaybeScriptWits)
            (map snd proposals)
            ( readOnlyReferenceInputs
                ++ getTxGuardReferenceInputs guardRequirements
            )

    let inputsThatRequireWitnessing = [input | (input, _) <- txins]
        allTxInputs = inputsThatRequireWitnessing ++ allReferenceInputs ++ filteredTxinsc ++ subTxInputs
        certsToQuery = (fst <$> certsAndMaybeScriptWits) ++ subTxCertificates

    -- Acquire once so address registration, balancing, the treasury value, and
    -- script-cost output use the same ledger state.
    -- Query deposits and pool state for certificates in the top-level
    -- transaction and its sub-transactions so we can balance the transaction correctly.
    ( balances
      , ( txEraUtxo
          , protocolParameters
          , eraHistory
          , systemStart
          , poolState
          , stakeDelegDeposits
          , _
          , featuredCurrentTreasuryValueM
          )
      ) <-
      fromExceptTCli $
        lift
          ( executeLocalStateQueryExpr nodeConnInfo Consensus.VolatileTip $ runExceptT $ do
              AnyCardanoEra nodeEra <-
                lift queryCurrentEra
                  & onLeft (left . TxCmdQueryConvenienceError . QceUnsupportedNtcVersion)
              void $
                testEquality era' nodeEra
                  & hoistMaybe (TxCmdTxNodeEraMismatchError $ NodeEraMismatchError era' nodeEra)
              (balances, _) <-
                lift (queryStakeAddresses eon allAddrHashes networkId)
                  & onLeft (left . TxCmdQueryConvenienceError . QceUnsupportedNtcVersion)
                  & onLeft (left . TxCmdQueryConvenienceError . QueryEraMismatch)
              balancingState <-
                lift (queryStateForBalancedTx era' allTxInputs (obtainCommonConstraints currentEra certsToQuery))
                  & onLeft (left . TxCmdQueryConvenienceError)
              pure (balances, balancingState)
          )
          & onLeft (left . TxCmdQueryConvenienceError . AcqFailure)
          & onLeft left

    let unregisteredAddresses =
          Set.filter
            (\stakeCred -> Map.notMember (makeStakeAddress networkId stakeCred) balances)
            allAddrHashes

    unless (null unregisteredAddresses)
      $ throwCliError
      $ TxCmdUnregisteredStakeAddress unregisteredAddresses

    let mCurrentTreasuryValue = case includeCurrentTreasuryValue of
          IncludeCurrentTreasuryValue -> unFeatured <$> featuredCurrentTreasuryValueM
          ExcludeCurrentTreasuryValue -> Nothing

    -- We need to construct the txBodycontent outside of runTxBuild
    (balancedTxBody@(Exp.UnsignedTx tx), txBodyContent) <-
      runTxBuild
        signedSubTxs
        allTxInputs
        txEraUtxo
        protocolParameters
        eraHistory
        systemStart
        (obtainCommonConstraints currentEra poolState)
        stakeDelegDeposits
        mScriptValidity
        txinsAndMaybeScriptWits
        allReferenceInputs
        filteredTxinsc
        mReturnCollateral
        mTotalCollateral
        txOuts
        changeAddresses
        (mintedMultiAsset, mintingWitnesses)
        mValidityLowerBound
        mValidityUpperBound
        certsAndMaybeScriptWits
        withdrawalsAndMaybeScriptWits
        directDeposits
        accountBalanceIntervals
        startingAccountBalanceIntervals
        guardRequirements
        txAuxScripts
        txMetadata
        mOverrideWitnesses
        votingProceduresAndMaybeScriptWits
        proposals
        mCurrentTreasuryValue
        mTreasuryDonation
        supplementalDatums

    -- TODO: Calculating the script cost should live as a different command.
    -- Why? Because then we can simply read a txbody and figure out
    -- the script cost vs having to build the tx body each time
    case buildOutputOptions of
      OutputScriptCostOnly fp -> do
        -- Warn that the parameter is deprecated to stderr
        runIO $
          IO.hPutStrLn
            IO.stderr
            ( "Warning: The `--calculate-plutus-script-cost` parameter is deprecated and will be "
                <> "removed in a future version. Please use the `calculate-script-cost` command instead."
            )

        let mTxProtocolParams = Exp.txProtocolParams txBodyContent

        pparams <-
          mTxProtocolParams & fromMaybeCli TxCmdProtocolParametersNotPresentInTxBody
        let executionUnitPrices :: L.Prices = obtainCommonConstraints (Exp.useEra @era) $ pparams ^. L.ppPricesL

        let ledgerUTxO =
              obtainCommonConstraints (Exp.useEra @era) $ Api.toLedgerUTxO (convert $ Exp.useEra @era) txEraUtxo
            scriptExecUnitsMap =
              Exp.evaluateTransactionExecutionUnits
                systemStart
                (toLedgerEpochInfo eraHistory)
                pparams
                (obtainCommonConstraints (Exp.useEra @era) ledgerUTxO)
                tx

        let scriptHashes = Exp.collectPlutusScriptHashes balancedTxBody ledgerUTxO

        scriptCostOutput <-
          fromEitherCli $
            renderScriptCostsWithScriptHashesMap
              executionUnitPrices
              scriptHashes
              scriptExecUnitsMap
        fromEitherIOCli @(FileError ())
          $ writeLazyByteStringFile fp
          $ encodePretty scriptCostOutput
      OutputTxBodyOnly fpath -> do
        let noWitTx = ShelleyTx (convert eon) $ obtainCommonConstraints (Exp.useEra @era) tx
        fromEitherCli $ validateCanonicalSubTransactions isCborOutCanonical eon noWitTx
        fromEitherIOCli $
          if isCborOutCanonical == TxCborCanonical
            then writeTxFileTextEnvelopeCanonical eon fpath noWitTx
            else writeTxFileTextEnvelope eon fpath noWitTx

runTransactionBuildEstimateCmd
  :: forall era e
   . Exp.IsEra era
  => Cmd.TransactionBuildEstimateCmdArgs era
  -> CIO e ()
runTransactionBuildEstimateCmd -- TODO change type
  Cmd.TransactionBuildEstimateCmdArgs
    { currentEra
    , mScriptValidity
    , shelleyWitnesses
    , mByronWitnesses
    , protocolParamsFile
    , totalUTxOValue
    , txins
    , readOnlyReferenceInputs = readOnlyRefIns
    , guardArguments
    , txinsc = txInsCollateral
    , mReturnCollateral = mReturnColl
    , txouts
    , changeAddress = TxOutChangeAddress changeAddr
    , mMintedAssets
    , mValidityLowerBound
    , mValidityUpperBound
    , certificates
    , withdrawals
    , directDeposits
    , accountBalanceIntervals
    , startingAccountBalanceIntervals
    , metadataSchema
    , scriptFiles
    , metadataFiles
    , voteFiles
    , proposalFiles
    , plutusCollateral
    , totalReferenceScriptSize
    , currentTreasuryValue
    , treasuryDonation
    , isCborOutCanonical
    , txBodyOutFile
    } = do
    guardRequirements <- case guardArguments of
      ConwayRequiredSignerArguments signers -> ConwayRequiredSigners <$> readConwayRequiredSigners signers
      DijkstraGuardArguments guards -> DijkstraGuards <$> readDijkstraGuards guards
    let sbe = convert currentEra

    ledgerPParams <-
      fromExceptTCli $
        readProtocolParameters @era protocolParamsFile

    txInsAndMaybeScriptWits <-
      readSpendScriptWitnesses txins

    certFilesAndMaybeScriptWits <-
      readCertificateScriptWitnesses @era certificates

    withdrawalsAndMaybeScriptWits <-
      mapM readWithdrawalScriptWitness withdrawals
    txMetadata <-
      readTxMetadata currentEra metadataSchema metadataFiles

    let (mas, sWitFiles) = fromMaybe mempty mMintedAssets
    valuesWithScriptWits <-
      (mas,) <$> mapM readMintScriptWitness sWitFiles

    scripts <-
      mapM (readFileScriptInAnyLang . unFile) scriptFiles
    txAuxScripts <-
      fromEitherCli $ validateTxAuxScripts scripts

    mReturnCollateralAndDatums <- mapM toTxOutInShelleyBasedEra mReturnColl
    let mReturnCollateral = fst <$> mReturnCollateralAndDatums
        returnCollDatums = maybe mempty snd mReturnCollateralAndDatums

    txOutsAndDatums <- mapM toTxOutInEra txouts
    let txOuts = map fst txOutsAndDatums
        supplementalDatums = mconcat (map snd txOutsAndDatums) <> returnCollDatums

    -- the same collateral input can be used for several plutus scripts
    let filteredTxinsc = nubOrd txInsCollateral

    -- Conway related
    votingProceduresAndMaybeScriptWits <-
      inEonForShelleyBasedEra
        (pure mempty)
        ( \w ->
            conwayEraOnwardsConstraints w $
              readVotingProceduresFiles voteFiles
        )
        sbe

    proposals <- readTxGovernanceActions proposalFiles

    certsAndMaybeScriptWits <-
      sequence $
        [ (,mSwit)
            <$> ( obtainCommonConstraints currentEra
                    $ fromEitherIOCli
                    $ readFileTextEnvelope (File certFile)
                )
        | (CertificateFile certFile, mSwit :: Exp.AnyWitness (Exp.LedgerEra era)) <-
            certFilesAndMaybeScriptWits
        ]

    txBodyContent <-
      fromEitherCli $
        constructTxBodyContent
          []
          mScriptValidity
          (Just ledgerPParams)
          txInsAndMaybeScriptWits
          readOnlyRefIns
          filteredTxinsc
          mReturnCollateral
          Nothing -- TODO: Remove total collateral parameter from estimateBalancedTxBody
          txOuts
          mValidityLowerBound
          mValidityUpperBound
          valuesWithScriptWits
          certsAndMaybeScriptWits
          withdrawalsAndMaybeScriptWits
          directDeposits
          accountBalanceIntervals
          startingAccountBalanceIntervals
          guardRequirements
          0
          txAuxScripts
          txMetadata
          votingProceduresAndMaybeScriptWits
          proposals
          currentTreasuryValue
          treasuryDonation
          supplementalDatums

    let stakeCredentialsToDeregisterMap = fromList $ catMaybes [getStakeDeregistrationInfo cert | (cert, _) <- certsAndMaybeScriptWits]
        poolsToDeregister =
          fromList $
            catMaybes [getPoolDeregistrationInfo Exp.useEra cert | (cert, _) <- certsAndMaybeScriptWits]
        totCol = fromMaybe 0 plutusCollateral
        pScriptExecUnits =
          obtainCommonConstraints currentEra $
            fromList
              [ (obtainCommonConstraints currentEra index, Exp.getAnyPlutusScriptWitnessExecutionUnits psw)
              | (sWitIndex, Exp.AnyScriptWitnessPlutus psw) <-
                  Exp.collectTxBodyScriptWitnesses txBodyContent
              , index <- maybeToList $ Api.fromScriptWitnessIndex (convert currentEra) sWitIndex
              ]

    balancedTxBody :: Exp.TxBodyContent (Exp.LedgerEra era) <-
      fromEitherCli
        $ first TxCmdFeeEstimationError
        $ Exp.estimateBalancedTxBody
          currentEra
          txBodyContent
          ledgerPParams
          poolsToDeregister
          stakeCredentialsToDeregisterMap
          pScriptExecUnits
          totCol
          shelleyWitnesses
          (fromMaybe 0 mByronWitnesses)
          (maybe 0 unReferenceScriptSize totalReferenceScriptSize)
          (anyAddressInShelleyBasedEra sbe changeAddr)
          (obtainCommonConstraints currentEra $ toLedgerValue (convert currentEra) totalUTxOValue)

    unsignedTx <-
      fromEitherCli
        $ first TxCmdMakeUnsignedTxError
        $ Exp.makeUnsignedTx currentEra balancedTxBody
    fromEitherCli $
      validateCanonicalSubTransactions
        isCborOutCanonical
        (convert currentEra)
        (unsignedToToApiTx unsignedTx)
    fromEitherIOCli
      $ ( if isCborOutCanonical == TxCborCanonical
            then writeTxFileTextEnvelopeCanonical
            else writeTxFileTextEnvelope
        )
        (convert currentEra)
        txBodyOutFile
      $ unsignedToToApiTx unsignedTx

unsignedToToApiTx :: forall era. Exp.IsEra era => Exp.UnsignedTx (Exp.LedgerEra era) -> Api.Tx era
unsignedToToApiTx (Exp.UnsignedTx lTx) =
  ShelleyTx (convert $ Exp.useEra @era) $ obtainCommonConstraints (Exp.useEra @era) lTx

fromShelleyLedgerPParamsShim
  :: Exp.Era era -> L.PParams (ShelleyLedgerEra era) -> L.PParams (Exp.LedgerEra era)
fromShelleyLedgerPParamsShim Exp.ConwayEra pp = pp
fromShelleyLedgerPParamsShim Exp.DijkstraEra pp = pp

getPoolDeregistrationInfo
  :: Exp.Era era
  -> Exp.Certificate (Exp.LedgerEra era)
  -> Maybe PoolId
getPoolDeregistrationInfo era (Exp.Certificate cert) =
  StakePoolKeyHash . fst
    <$> (obtainCommonConstraints era L.getRetirePoolTxCert cert :: Maybe (L.KeyHash L.StakePool, EpochNo))

getStakeDeregistrationInfo
  :: forall era
   . Exp.IsEra era
  => Exp.Certificate (Exp.LedgerEra era)
  -> Maybe (StakeCredential, Lovelace)
getStakeDeregistrationInfo (Exp.Certificate cert) =
  getConwayDeregistrationInfo Exp.useEra cert

getConwayDeregistrationInfo
  :: forall era
   . Exp.Era era
  -> L.TxCert (Exp.LedgerEra era)
  -> Maybe (StakeCredential, Lovelace)
getConwayDeregistrationInfo e cert = do
  (stakeCred, depositRefund) <- obtainCommonConstraints e $ L.getUnRegDepositTxCert cert
  return (fromShelleyStakeCredential stakeCred, depositRefund)

runTransactionBuildRawCmd
  :: forall era e
   . Cmd.TransactionBuildRawCmdArgs era
  -> CIO e ()
runTransactionBuildRawCmd
  Cmd.TransactionBuildRawCmdArgs
    { eon
    , mScriptValidity
    , txIns
    , readOnlyRefIns
    , txInsCollateral
    , mReturnCollateral = mReturnColl
    , mTotalCollateral
    , guardArguments
    , txouts
    , mMintedAssets
    , mValidityLowerBound
    , mValidityUpperBound
    , fee
    , certificates
    , withdrawals
    , directDeposits
    , accountBalanceIntervals
    , startingAccountBalanceIntervals
    , metadataSchema
    , scriptFiles
    , metadataFiles
    , mProtocolParamsFile
    , voteFiles
    , proposalFiles
    , mCurrentTreasuryValue
    , mTreasuryDonation
    , subTransactionFiles
    , isCborOutCanonical
    , txBodyOutFile
    } = Exp.obtainCommonConstraints eon $ do
    guardRequirements <- case guardArguments of
      ConwayRequiredSignerArguments signers -> ConwayRequiredSigners <$> readConwayRequiredSigners signers
      DijkstraGuardArguments guards -> DijkstraGuards <$> readDijkstraGuards guards
    signedSubTxs <- readSignedSubTransactions subTransactionFiles

    txInsAndMaybeScriptWits <-
      readSpendScriptWitnesses txIns

    certFilesAndMaybeScriptWits :: [(CertificateFile, Exp.AnyWitness (Exp.LedgerEra era))] <-
      readCertificateScriptWitnesses certificates

    withdrawalsAndMaybeScriptWits <-
      mapM readWithdrawalScriptWitness withdrawals
    txMetadata <-
      readTxMetadata (convert Exp.useEra) metadataSchema metadataFiles

    let (mas, sWitFiles) = fromMaybe mempty mMintedAssets
    valuesWithScriptWits <-
      (mas,)
        <$> mapM readMintScriptWitness sWitFiles

    scripts <-
      mapM (readFileScriptInAnyLang . unFile) scriptFiles
    txAuxScripts <-
      fromEitherCli $
        validateTxAuxScripts scripts

    pparams <- forM mProtocolParamsFile $ \ppf ->
      fromExceptTCli (readProtocolParameters ppf)

    let mLedgerPParams = LedgerProtocolParameters <$> pparams

    mReturnCollateralAndDatums <- mapM toTxOutInShelleyBasedEra mReturnColl
    let mReturnCollateral = fst <$> mReturnCollateralAndDatums
        returnCollDatums = maybe mempty snd mReturnCollateralAndDatums

    txOutsAndDatums <- mapM toTxOutInEra txouts
    let txOuts = map fst txOutsAndDatums
        supplementalDatums = mconcat (map snd txOutsAndDatums) <> returnCollDatums

    -- the same collateral input can be used for several plutus scripts
    let filteredTxinsc = toList @(Set _) $ fromList txInsCollateral

    -- Conway related
    votingProceduresAndMaybeScriptWits <-
      conwayEraOnwardsConstraints (convert $ Exp.useEra @era) $
        readVotingProceduresFiles voteFiles

    proposals <-
      readTxGovernanceActions @era proposalFiles

    certsAndMaybeScriptWits <-
      sequence
        [ (,mSwit)
            <$> ( obtainCommonConstraints eon
                    $ fromEitherIOCli
                    $ readFileTextEnvelope (File certFile)
                )
        | (CertificateFile certFile, mSwit) <- certFilesAndMaybeScriptWits
        ]
    txBody :: Exp.UnsignedTx (Exp.LedgerEra era) <-
      fromEitherCli $
        runTxBuildRaw
          signedSubTxs
          mScriptValidity
          txInsAndMaybeScriptWits
          readOnlyRefIns
          filteredTxinsc
          mReturnCollateral
          mTotalCollateral
          txOuts
          mValidityLowerBound
          mValidityUpperBound
          fee
          valuesWithScriptWits
          certsAndMaybeScriptWits
          withdrawalsAndMaybeScriptWits
          directDeposits
          accountBalanceIntervals
          startingAccountBalanceIntervals
          guardRequirements
          txAuxScripts
          txMetadata
          mLedgerPParams
          votingProceduresAndMaybeScriptWits
          proposals
          mCurrentTreasuryValue
          mTreasuryDonation
          supplementalDatums
    let Exp.UnsignedTx lTx = txBody
        noWitTx = ShelleyTx (convert eon) lTx
    fromEitherCli $ validateCanonicalSubTransactions isCborOutCanonical (convert Exp.useEra) noWitTx
    fromEitherIOCli $
      if isCborOutCanonical == TxCborCanonical
        then writeTxFileTextEnvelopeCanonical (convert Exp.useEra) txBodyOutFile noWitTx
        else writeTxFileTextEnvelope (convert Exp.useEra) txBodyOutFile noWitTx

runTxBuildRaw
  :: Exp.IsEra era
  => [Exp.SignedSubTx]
  -- ^ Signed sub-transactions to embed (Dijkstra era onwards)
  -> Maybe ScriptValidity
  -- ^ Mark script as expected to pass or fail validation
  -> [(TxIn, Exp.AnyWitness (Exp.LedgerEra era))]
  -- ^ TxIn with potential script witness
  -> [TxIn]
  -- ^ Read only reference inputs
  -> [TxIn]
  -- ^ TxIn for collateral
  -> Maybe (Exp.TxOut (Exp.LedgerEra era))
  -- ^ Return collateral
  -> Maybe Lovelace
  -- ^ Total collateral
  -> [Exp.TxOut (Exp.LedgerEra era)]
  -> Maybe SlotNo
  -- ^ Tx lower bound
  -> TxValidityUpperBound era
  -- ^ Tx upper bound
  -> Lovelace
  -- ^ Tx fee
  -> (L.MultiAsset, [(PolicyId, Exp.AnyScriptWitness (Exp.LedgerEra era))])
  -- ^ Multi-Asset minted value(s)
  -> [(Exp.Certificate (Exp.LedgerEra era), Exp.AnyWitness (Exp.LedgerEra era))]
  -- ^ Certificate with potential script witness
  -> [(StakeAddress, Lovelace, Exp.AnyWitness (Exp.LedgerEra era))]
  -> [(StakeAddress, Lovelace)]
  -- ^ Direct ADA deposits as recipient stake addresses and amounts in lovelace.
  -> [(StakeAddress, L.AccountBalanceInterval (Exp.LedgerEra era))]
  -> [(StakeAddress, L.AccountBalanceInterval (Exp.LedgerEra era))]
  -> TxGuardRequirements era
  -- ^ Conway required signers or Dijkstra key and script guards
  -> TxAuxScripts era
  -> TxMetadataInEra era
  -> Maybe (LedgerProtocolParameters era)
  -> [(VotingProcedures era, Exp.AnyWitness (Exp.LedgerEra era))]
  -> [(Proposal era, Exp.AnyWitness (Exp.LedgerEra era))]
  -> Maybe TxCurrentTreasuryValue
  -> Maybe TxTreasuryDonation
  -> Map.Map DataHash (L.Data (Exp.LedgerEra era))
  -- ^ Supplemental datums
  -> Either TxCmdError (Exp.UnsignedTx (Exp.LedgerEra era))
runTxBuildRaw
  subTxs
  mScriptValidity
  inputsAndMaybeScriptWits
  readOnlyRefIns
  txinsc
  mReturnCollateral
  mTotCollateral
  txouts
  mLowerBound
  mUpperBound
  fee
  valuesWithScriptWits
  certsAndMaybeSriptWits
  withdrawals
  directDeposits
  accountBalanceIntervals
  startingAccountBalanceIntervals
  guardRequirements
  txAuxScripts
  txMetadata
  mpparams
  votingProcedures
  proposals
  mCurrentTreasury
  mTreasuryDonation
  suppDatums = do
    txBodyContent <-
      constructTxBodyContent
        subTxs
        mScriptValidity
        (fromShelleyLedgerPParamsShim Exp.useEra . unLedgerProtocolParameters <$> mpparams)
        inputsAndMaybeScriptWits
        readOnlyRefIns
        txinsc
        mReturnCollateral
        mTotCollateral
        txouts
        mLowerBound
        mUpperBound
        valuesWithScriptWits
        certsAndMaybeSriptWits
        withdrawals
        directDeposits
        accountBalanceIntervals
        startingAccountBalanceIntervals
        guardRequirements
        fee
        txAuxScripts
        txMetadata
        votingProcedures
        proposals
        mCurrentTreasury
        mTreasuryDonation
        suppDatums

    first TxCmdMakeUnsignedTxError $ Exp.makeUnsignedTx Exp.useEra txBodyContent

-- | Apply the era-specific requirements when constructing the transaction body.
setTxGuardRequirements
  :: TxGuardRequirements era
  -> Exp.TxBodyContent (Exp.LedgerEra era)
  -> Exp.TxBodyContent (Exp.LedgerEra era)
setTxGuardRequirements (ConwayRequiredSigners keys) =
  Exp.setTxExtraKeyWits (Exp.TxExtraKeyWitnesses keys)
setTxGuardRequirements (DijkstraGuards guards) = Exp.setTxGuards guards

constructTxBodyContent
  :: forall era
   . Exp.IsEra era
  => [Exp.SignedSubTx]
  -- ^ Signed sub-transactions to embed (Dijkstra era onwards)
  -> Maybe ScriptValidity
  -> Maybe (L.PParams (Exp.LedgerEra era))
  -> [(TxIn, Exp.AnyWitness (Exp.LedgerEra era))]
  -- ^ TxIn with potential script witness
  -> [TxIn]
  -- ^ Read only reference inputs
  -> [TxIn]
  -- ^ TxIn for collateral
  -> Maybe (Exp.TxOut (Exp.LedgerEra era))
  -- ^ Return collateral
  -> Maybe Lovelace
  -- ^ Total collateral
  -> [Exp.TxOut (Exp.LedgerEra era)]
  -- ^ Normal outputs
  -> Maybe SlotNo
  -- ^ Tx lower bound
  -> TxValidityUpperBound era
  -- ^ Tx upper bound
  -> (L.MultiAsset, [(PolicyId, Exp.AnyScriptWitness (Exp.LedgerEra era))])
  -- ^ Multi-Asset value(s)
  -> [(Exp.Certificate (Exp.LedgerEra era), Exp.AnyWitness (Exp.LedgerEra era))]
  -- ^ Certificate with potential script witness
  -> [(StakeAddress, Lovelace, Exp.AnyWitness (Exp.LedgerEra era))]
  -- ^ Withdrawals
  -> [(StakeAddress, Lovelace)]
  -- ^ Direct ADA deposits as recipient stake addresses and amounts in lovelace.
  -> [(StakeAddress, L.AccountBalanceInterval (Exp.LedgerEra era))]
  -> [(StakeAddress, L.AccountBalanceInterval (Exp.LedgerEra era))]
  -> TxGuardRequirements era
  -- ^ Conway required signers or Dijkstra key and script guards
  -> Lovelace
  -- ^ Tx fee
  -> TxAuxScripts era
  -> TxMetadataInEra era
  -> [(VotingProcedures era, Exp.AnyWitness (Exp.LedgerEra era))]
  -> [(Proposal era, Exp.AnyWitness (Exp.LedgerEra era))]
  -> Maybe TxCurrentTreasuryValue
  -> Maybe TxTreasuryDonation
  -- ^ The current treasury value and the donation. This is a stop gap as the
  -- semantics of the donation and treasury value depend on the script languages
  -- being used.
  -> Map.Map DataHash (L.Data (Exp.LedgerEra era))
  -- ^ Supplemental datums
  -> Either TxCmdError (Exp.TxBodyContent (Exp.LedgerEra era))
constructTxBodyContent
  subTxs
  mScriptValidity
  mPparams
  inputsAndMaybeScriptWits
  readOnlyRefIns
  txinsc
  mReturnCollateral
  mTotCollateral
  txouts
  mLowerBound
  (TxValidityUpperBound _ mUpperBound)
  valuesWithScriptWits
  certsAndMaybeScriptWits
  withdrawals
  directDeposits
  accountBalanceIntervals
  startingAccountBalanceIntervals
  guardRequirements
  fee
  txAuxScripts
  txMetadata
  votingProcedures
  proposals
  mCurrentTreasury
  mTreasuryDonation
  suppDatums =
    do
      let allReferenceInputs =
            getAllReferenceInputs
              (map snd inputsAndMaybeScriptWits)
              (map snd $ snd valuesWithScriptWits)
              (map snd certsAndMaybeScriptWits)
              (map (\(_, _, mSwit) -> mSwit) withdrawals)
              (map snd votingProcedures)
              (map snd proposals)
              ( readOnlyRefIns
                  ++ getTxGuardReferenceInputs guardRequirements
              )
      -- TODO The last argument of validateTxInsReference is a datum set from reference inputs
      -- Should we allow providing of datum from CLI?
      -- TODO: Figure how to expose resolved datums

      let txRetCollateral :: Maybe (Exp.TxReturnCollateral (Exp.LedgerEra era)) =
            mReturnCollateral <&> \(Exp.TxOut o) ->
              Exp.TxReturnCollateral (o :: (L.TxOut (Exp.LedgerEra era)))

      let refInputs = Exp.TxInsReference allReferenceInputs Set.empty
          auxScripts = case txAuxScripts of
            TxAuxScriptsNone -> []
            -- TODO: Auxiliary scripts cannot be plutus scripts
            TxAuxScripts _ scripts -> mapMaybe scriptInEraToSimpleScript scripts
          txTotCollateral = Exp.TxTotalCollateral <$> (mTotCollateral :: Maybe L.Coin)
          expTxMetadata = case txMetadata of
            TxMetadataNone -> TxMetadata mempty
            TxMetadataInEra _ mDat -> mDat

      validatedMintValue <- createTxMintValue valuesWithScriptWits
      let vProcedures = convertVotingProcedures votingProcedures
      validatedVotingProcedures <-
        first (TxCmdVotingError . TxVotingError) $
          Exp.mkTxVotingProcedures vProcedures
      let txProposals = [(obtainCommonConstraints (Exp.useEra @era) p, w) | (Proposal p, w) <- proposals]
      let validatedTxProposals =
            Exp.mkTxProposalProcedures txProposals
      let validatedCurrentTreasuryValue = unTxCurrentTreasuryValue <$> mCurrentTreasury
          validatedTreasuryDonation = unTxTreasuryDonation <$> mTreasuryDonation
      validatedDirectDeposits <- convertDirectDeposits directDeposits
      validatedIntervals <-
        convertAccountBalanceIntervals accountBalanceIntervalOptionName accountBalanceIntervals
      validatedStartingIntervals <-
        convertAccountBalanceIntervals
          startingAccountBalanceIntervalOptionName
          startingAccountBalanceIntervals
      let validatedWithdrawals = Exp.TxWithdrawals withdrawals
      return
        ( Exp.defaultTxBodyContent
            & Exp.setTxIns inputsAndMaybeScriptWits
            & Exp.setTxInsCollateral txinsc
            & Exp.setTxInsReference refInputs
            & Exp.setTxOuts txouts
            & maybe id Exp.setTxReturnCollateral txRetCollateral
            & maybe id Exp.setTxTotalCollateral txTotCollateral
            & Exp.setTxFee fee
            & maybe id Exp.setTxValidityLowerBound mLowerBound
            & maybe id Exp.setTxValidityUpperBound mUpperBound
            & Exp.setTxMetadata expTxMetadata
            & Exp.setTxAuxScripts auxScripts
            & Exp.setTxWithdrawals validatedWithdrawals
            & Exp.setTxDirectDeposits validatedDirectDeposits
            & Exp.setTxAccountBalanceIntervals validatedIntervals
            & Exp.setTxStartingAccountBalanceIntervals validatedStartingIntervals
            & setTxGuardRequirements guardRequirements
            & maybe id (Exp.setTxProtocolParams . Exp.obtainCommonConstraints (Exp.useEra @era)) mPparams
            & Exp.setTxCertificates
              (Exp.mkTxCertificates Exp.useEra certsAndMaybeScriptWits)
            & Exp.setTxMintValue validatedMintValue
            & Exp.setTxScriptValidity (fromMaybe ScriptValid mScriptValidity)
            & Exp.setTxVotingProcedures validatedVotingProcedures
            & Exp.setTxProposalProcedures validatedTxProposals
            & maybe id Exp.setTxCurrentTreasuryValue validatedCurrentTreasuryValue
            & maybe id Exp.setTxTreasuryDonation validatedTreasuryDonation
            & Exp.setTxSupplementalDatums suppDatums
            & embedSubTransactions
        )
   where
    -- Sub-transactions only exist in Dijkstra. The parser does not accept
    -- @--signed-sub-tx-file@ in Conway, so the list is empty there.
    embedSubTransactions
      :: Exp.TxBodyContent (Exp.LedgerEra era) -> Exp.TxBodyContent (Exp.LedgerEra era)
    embedSubTransactions = case Exp.useEra @era of
      Exp.ConwayEra -> id
      Exp.DijkstraEra -> Exp.setTxSignedSubTransactions subTxs

runTxBuild
  :: forall era e
   . Exp.IsEra era
  => [Exp.SignedSubTx]
  -> [TxIn]
  -- ^ All spending, reference, and collateral inputs included in the query.
  -> UTxO era
  -- ^ UTxO of the inputs above, queried by the caller together with the state below
  -> LedgerProtocolParameters era
  -> EraHistory
  -> SystemStart
  -> L.PState (Exp.LedgerEra era)
  -- ^ Active and pending parameters for pools registered or updated in the transaction.
  -> Map.Map StakeCredential Lovelace
  -- ^ Deposit refunds for the transaction's certificates
  -> Maybe ScriptValidity
  -- ^ Mark script as expected to pass or fail validation
  -> [(TxIn, Exp.AnyWitness (Exp.LedgerEra era))]
  -- ^ Read only reference inputs
  -> [TxIn]
  -- ^ TxIn with potential script witness
  -> [TxIn]
  -- ^ TxIn for collateral
  -> Maybe (Exp.TxOut (Exp.LedgerEra era))
  -- ^ Return collateral
  -> Maybe Lovelace
  -- ^ Total collateral
  -> [Exp.TxOut (Exp.LedgerEra era)]
  -- ^ Normal outputs
  -> TxOutChangeAddress
  -- ^ A change output
  -> (L.MultiAsset, [(PolicyId, Exp.AnyScriptWitness (Exp.LedgerEra era))])
  -- ^ Multi-Asset value(s)
  -> Maybe SlotNo
  -- ^ Tx lower bound
  -> TxValidityUpperBound era
  -- ^ Tx upper bound
  -> [(Exp.Certificate (Exp.LedgerEra era), Exp.AnyWitness (Exp.LedgerEra era))]
  -- ^ Certificate with potential script witness
  -> [(StakeAddress, Lovelace, Exp.AnyWitness (Exp.LedgerEra era))]
  -> [(StakeAddress, Lovelace)]
  -- ^ Direct ADA deposits as recipient stake addresses and amounts in lovelace.
  -> [(StakeAddress, L.AccountBalanceInterval (Exp.LedgerEra era))]
  -> [(StakeAddress, L.AccountBalanceInterval (Exp.LedgerEra era))]
  -> TxGuardRequirements era
  -- ^ Conway required signers or Dijkstra key and script guards
  -> TxAuxScripts era
  -> TxMetadataInEra era
  -> Maybe Word
  -> [(VotingProcedures era, Exp.AnyWitness (Exp.LedgerEra era))]
  -> [(Proposal era, Exp.AnyWitness (Exp.LedgerEra era))]
  -> Maybe TxCurrentTreasuryValue
  -> Maybe TxTreasuryDonation
  -- ^ The current treasury value and the donation.
  -> Map.Map DataHash (L.Data (Exp.LedgerEra era))
  -- ^ Supplemental datums
  -> CIO e (Exp.UnsignedTx (Exp.LedgerEra era), Exp.TxBodyContent (Exp.LedgerEra era))
runTxBuild
  signedSubTxs
  allTxInputs
  txEraUtxo
  pparams
  eraHistory
  systemStart
  poolState
  stakeDelegDeposits
  mScriptValidity
  inputsAndMaybeScriptWits
  readOnlyRefIns
  txinsc
  mReturnCollateral
  mTotCollateral
  txouts
  (TxOutChangeAddress changeAddr)
  mintValueWithScriptWits
  mLowerBound
  mUpperBound
  certsAndMaybeScriptWits
  withdrawals
  directDeposits
  accountBalanceIntervals
  startingAccountBalanceIntervals
  guardRequirements
  txAuxScripts
  txMetadata
  mOverrideWits
  votingProcedures
  proposals
  mCurrentTreasury
  mTreasuryDonation
  suppDatums = do
    let sbe = convert (Exp.useEra @era)
    shelleyBasedEraConstraints sbe $ do
      let era = toCardanoEra sbe

      txBodyContent <-
        fromEitherCli $
          constructTxBodyContent
            signedSubTxs
            mScriptValidity
            (Just $ fromShelleyLedgerPParamsShim Exp.useEra $ unLedgerProtocolParameters pparams)
            inputsAndMaybeScriptWits
            readOnlyRefIns
            txinsc
            mReturnCollateral
            mTotCollateral
            txouts
            mLowerBound
            mUpperBound
            mintValueWithScriptWits
            certsAndMaybeScriptWits
            withdrawals
            directDeposits
            accountBalanceIntervals
            startingAccountBalanceIntervals
            guardRequirements
            0
            txAuxScripts
            txMetadata
            votingProcedures
            proposals
            mCurrentTreasury
            mTreasuryDonation
            suppDatums

      fromEitherCli . first TxCmdTxInsDoNotExist $
        txInsExistInUTxO allTxInputs txEraUtxo
      fromEitherCli . first TxCmdQueryNotScriptLocked $
        notScriptLockedTxIns txinsc txEraUtxo
      let ledgerUTxO = Api.toLedgerUTxO (convert Exp.useEra) txEraUtxo
      cAddr <-
        either (error $ "runTxBuild: Byron address used: " <> show changeAddr) pure $
          anyAddressInEra era changeAddr -- should this throw instead?
      r@(unsignedTx, _) <-
        fromEitherCli . first (TxCmdBalanceTxBody . AnyTxBodyErrorAutoBalance) $
          Exp.makeTransactionBodyAutoBalance
            systemStart
            (toLedgerEpochInfo eraHistory)
            (Exp.obtainCommonConstraints (Exp.useEra @era) $ unLedgerProtocolParameters pparams)
            poolState
            stakeDelegDeposits
            (obtainCommonConstraints (Exp.useEra @era) ledgerUTxO)
            txBodyContent
            cAddr
            mOverrideWits
      -- Check to see if we lost any scripts during balancing
      scriptWitnessesBeforeBalance <-
        fromEitherCli . first TxCmdCBORDecodeError $
          Exp.extractAllIndexedPlutusScriptWitnesses Exp.useEra txBodyContent
      scriptWitnessesAfterBalance <-
        fromEitherCli . first TxCmdCBORDecodeError $
          Exp.extractAllIndexedPlutusScriptWitnesses Exp.useEra (snd r)
      when
        ( length scriptWitnessesBeforeBalance
            /= length scriptWitnessesAfterBalance
        )
        $ throwCliError
        $ LostScriptWitnesses scriptWitnessesBeforeBalance scriptWitnessesAfterBalance

      runIO . IO.hPutStrLn IO.stderr . docToString $
        "Estimated transaction fee:" <+> pretty (Exp.getUnsignedTxFee unsignedTx)

      return r

-- ----------------------------------------------------------------------------
-- Transaction body validation and conversion
--

-- ----------------------------------------------------------------------------
-- Transaction signing
--

runTransactionSignCmd
  :: ()
  => Cmd.TransactionSignCmdArgs
  -> ExceptT TxCmdError IO ()
runTransactionSignCmd
  Cmd.TransactionSignCmdArgs
    { txOrTxBodyFile = txOrTxBody
    , witnessSigningData
    , mNetworkId
    , isCborOutCanonical
    , outTxFile
    } = do
    sks <- forM witnessSigningData $ \d ->
      lift (readWitnessSigningData d)
        & onLeft (left . TxCmdReadWitnessSigningDataError)

    let (sksByron, sksShelley) = partitionSomeWitnesses $ map categoriseSomeSigningWitness sks

    case txOrTxBody of
      InputTxFile (File inputTxFilePath) -> do
        inputTxFile <- liftIO $ fileOrPipe inputTxFilePath
        anyTx <- lift (readFileTx inputTxFile) & onLeft (left . TxCmdTextEnvError)

        InAnyShelleyBasedEra sbe tx@(ShelleyTx _ ledgerTx) <- pure anyTx

        let existingTxKeyWits = getTxWitnesses tx
            ledgerTxBody = shelleyBasedEraConstraints sbe $ ledgerTx ^. L.bodyTxL

        byronWitnesses <-
          firstExceptT TxCmdBootstrapWitnessError . liftEither
            $ forM sksByron
            $ shelleyBasedEraConstraints sbe
            $ mkShelleyBootstrapWitness sbe mNetworkId ledgerTxBody

        let newShelleyKeyWits = map (makeShelleyKeyWitness' sbe ledgerTxBody) sksShelley
            allKeyWits = existingTxKeyWits ++ newShelleyKeyWits ++ byronWitnesses
            signedTx = addWitnesses allKeyWits tx

        liftEither $ validateCanonicalSubTransactions isCborOutCanonical sbe signedTx
        modifyError TxCmdWriteFileError
          $ hoistIOEither
          $ if isCborOutCanonical == TxCborCanonical
            then writeTxFileTextEnvelopeCanonical sbe outTxFile signedTx
            else writeTxFileTextEnvelope sbe outTxFile signedTx
      InputTxBodyFile (File txbodyFilePath) -> do
        txbodyFile <- liftIO $ fileOrPipe txbodyFilePath
        unwitnessed <-
          firstExceptT TxCmdTextEnvError . newExceptT $
            readFileTxBody txbodyFile

        case unwitnessed of
          IncompleteTxBody sbe (Exp.UnsignedTx ledgerTx) -> do
            let ledgerTxBody = ledgerTx ^. L.bodyTxL
                unsignedTxAsTx = ShelleyTx sbe ledgerTx

            -- Byron witnesses require the network ID. This can either be provided
            -- directly or derived from a provided Byron address.
            byronWitnesses <-
              firstExceptT TxCmdBootstrapWitnessError . liftEither
                $ forM sksByron
                $ mkShelleyBootstrapWitness sbe mNetworkId ledgerTxBody

            let shelleyKeyWitnesses = map (makeShelleyKeyWitness' sbe ledgerTxBody) sksShelley
                tx = addWitnesses (byronWitnesses ++ shelleyKeyWitnesses) unsignedTxAsTx

            liftEither $ validateCanonicalSubTransactions isCborOutCanonical sbe tx
            modifyError TxCmdWriteFileError
              $ hoistIOEither
              $ if isCborOutCanonical == TxCborCanonical
                then writeTxFileTextEnvelopeCanonical sbe outTxFile tx
                else writeTxFileTextEnvelope sbe outTxFile tx

-- ----------------------------------------------------------------------------
-- Transaction submission
--

runTransactionSubmitCmd
  :: ()
  => Cmd.TransactionSubmitCmdArgs
  -> CIO e ()
runTransactionSubmitCmd
  Cmd.TransactionSubmitCmdArgs
    { nodeConnInfo
    , txFile
    } = do
    txFileOrPipe <- runIO $ fileOrPipe txFile
    InAnyShelleyBasedEra era tx@(ShelleyTx _ ledgerTx) <-
      runIO (readFileTx txFileOrPipe) >>= fromEitherCli . first TxCmdTextEnvError
    let txInMode = TxInMode era tx
    res <- runIO $ submitTxToNodeLocal nodeConnInfo txInMode
    case res of
      TxSubmitSuccess -> do
        runIO $
          Text.hPutStrLn IO.stderr "Transaction successfully submitted. Transaction hash is:"
        fromStdoutIOCli
          $ LBS.putStrLn
          $ Aeson.encode
          $ TxSubmissionResult
          $ shelleyBasedEraConstraints era
          $ getTxIdShelley era (ledgerTx ^. L.bodyTxL)
      TxSubmitFail reason ->
        case reason of
          TxValidationErrorInCardanoMode err -> throwCliError . TxCmdTxSubmitError . Text.pack $ show err
          TxValidationEraMismatch mismatchErr -> throwCliError $ TxCmdTxSubmitErrorEraMismatch mismatchErr
      TxSubmitError err -> throwCliError . TxCmdTxSubmitError . Text.pack $ show err

-- ----------------------------------------------------------------------------
-- Transaction fee calculation
--

runTransactionCalculateMinFeeCmd
  :: ()
  => Cmd.TransactionCalculateMinFeeCmdArgs
  -> CIO e ()
runTransactionCalculateMinFeeCmd
  Cmd.TransactionCalculateMinFeeCmdArgs
    { txBodyFile = File txbodyFilePath
    , protocolParamsFile = protocolParamsFile
    , txShelleyWitnessCount = TxShelleyWitnessCount nShelleyKeyWitnesses
    , txByronWitnessCount = TxByronWitnessCount nByronKeyWitnesses
    , referenceScriptSize = ReferenceScriptSize sReferenceScript
    , outputFormat
    , outFile
    } = do
    txbodyFile <- liftIO $ fileOrPipe txbodyFilePath
    IncompleteTxBody (sbe :: ShelleyBasedEra era) (Exp.UnsignedTx ledgerTx) <-
      fromEitherIOCli $
        readFileTxBody txbodyFile

    let nShelleyKeyWitW32 :: Word
        nShelleyKeyWitW32 = fromIntegral nShelleyKeyWitnesses

    era <- fromEitherCli $ Exp.sbeToEra sbe
    (lpparams :: L.PParams (Exp.LedgerEra era)) <-
      fromExceptTCli @ProtocolParamsError
        $ Exp.obtainCommonConstraints era
        $ readProtocolParameters protocolParamsFile

    let unsignedTx :: Exp.UnsignedTx (Exp.LedgerEra era)
        unsignedTx = obtainCommonConstraints era $ Exp.UnsignedTx ledgerTx

        shelleyfee :: Lovelace
        shelleyfee =
          obtainCommonConstraints era $
            Exp.evaluateTransactionFee lpparams unsignedTx nShelleyKeyWitW32 0 sReferenceScript

        txFeePerByte :: L.CoinPerByte
        txFeePerByte = obtainCommonConstraints era $ lpparams ^. L.ppTxFeePerByteL

        byronfee :: Lovelace
        byronfee = calculateByronWitnessFees txFeePerByte nByronKeyWitnesses

        fee :: Lovelace
        fee = shelleyfee + byronfee

        textToWrite = docToText $ pretty fee
        content = Aeson.object ["fee" .= fee]

    outputFormat
      & ( id
            . Vary.on
              ( \FormatJson -> case outFile of
                  Nothing ->
                    fromStdoutIOCli
                      $ LBS.putStrLn
                      $ Json.encodeJson content
                  Just file ->
                    fromEitherIOCli @(FileError ())
                      $ writeLazyByteStringFile file
                      $ Json.encodeJson content
              )
            . Vary.on
              ( \FormatText -> case outFile of
                  Nothing -> fromStdoutIOCli $ Text.putStrLn textToWrite
                  Just file ->
                    fromEitherIOCli @(FileError ()) $ writeTextFile file textToWrite
              )
            . Vary.on
              ( \FormatYaml -> case outFile of
                  Nothing ->
                    fromStdoutIOCli
                      $ LBS.putStrLn
                      $ Json.encodeYaml content
                  Just file ->
                    fromEitherIOCli @(FileError ())
                      $ writeLazyByteStringFile file
                      $ Json.encodeYaml content
              )
            $ Vary.exhaustiveCase
        )

-- Extra logic to handle byron witnesses.
-- TODO: move this to Cardano.API.Fee.evaluateTransactionFee.
calculateByronWitnessFees
  :: ()
  => L.CoinPerByte
  -- ^ The tx fee per byte (from protocol parameters)
  -> Int
  -- ^ The number of Byron key witnesses
  -> Lovelace
calculateByronWitnessFees (L.CoinPerByte txFeePerByte) byronwitcount =
  L.Coin $
    toInteger (L.fromCompact txFeePerByte)
      * toInteger byronwitcount
      * toInteger sizeByronKeyWitnesses
 where
  sizeByronKeyWitnesses = smallArray + keyObj + sigObj + ccodeObj + attrsObj

  smallArray = 1

  keyObj = 2 + keyLen
  keyLen = 32

  sigObj = 2 + sigLen
  sigLen = 64

  ccodeObj = 2 + ccodeLen
  ccodeLen = 32

  attrsObj = 2 + Data.Bytestring.length attributes

  -- We assume testnet network magic here to avoid having
  -- to thread the actual network ID into this function
  -- merely to calculate the fees of byron witnesses more accurately.
  -- This may slightly over-estimate min fees for byron witnesses
  -- in mainnet transaction by one Word32 per witness.
  attributes =
    CBOR.serialize' $
      Byron.mkAttributes
        Byron.AddrAttributes
          { Byron.aaVKDerivationPath = Nothing
          , Byron.aaNetworkMagic = Byron.NetworkTestnet maxBound
          }

-- ----------------------------------------------------------------------------
-- Transaction fee calculation
--

runTransactionCalculateMinValueCmd
  :: ()
  => Cmd.TransactionCalculateMinValueCmdArgs era
  -> CIO e ()
runTransactionCalculateMinValueCmd
  Cmd.TransactionCalculateMinValueCmdArgs
    { era = era :: Exp.Era era
    , protocolParamsFile
    , txOut
    } = do
    pp :: L.PParams (Exp.LedgerEra era) <-
      fromExceptTCli @ProtocolParamsError
        (obtainCommonConstraints era $ readProtocolParameters protocolParamsFile)
    (out, _suppDatums :: Map.Map DataHash (L.Data (Exp.LedgerEra era))) <-
      obtainCommonConstraints era $ toTxOutInShelleyBasedEra txOut

    let minValue = Exp.calculateMinimumUTxO pp out
    fromStdoutIOCli $ IO.print minValue

runTransactionCalculatePlutusScriptCostCmd
  :: Cmd.TransactionCalculatePlutusScriptCostCmdArgs era -> CIO e ()
runTransactionCalculatePlutusScriptCostCmd
  Cmd.TransactionCalculatePlutusScriptCostCmdArgs
    { nodeContextInfoSource
    , txFileIn
    , outputFile
    } = do
    txFileOrPipeIn <- runIO $ fileOrPipe txFileIn
    InAnyShelleyBasedEra txEra tx@(ShelleyTx sbe ledgerTx) <-
      runIO (readFileTx txFileOrPipeIn) >>= fromEitherCli . first TxCmdTextEnvError

    let relevantTxIns :: Set TxIn
        relevantTxIns = Set.map fromShelleyTxIn $ shelleyBasedEraConstraints sbe (ledgerTx ^. bodyTxL . allInputsTxBodyF)

    (AnyCardanoEra nodeEra, systemStart, eraHistory, txEraUtxo, pparams) <-
      case nodeContextInfoSource of
        NodeConnectionInfo nodeConnInfo -> do
          checkNodeNetworkId nodeConnInfo
          runIO
            ( executeLocalStateQueryExpr nodeConnInfo Consensus.VolatileTip $ do
                eCurrentEra <- queryCurrentEra
                eSystemStart <- querySystemStart
                eEraHistory <- queryEraHistory
                eeUtxo <- queryUtxo txEra (QueryUTxOByTxIn relevantTxIns)
                ePp <- queryExpr $ QueryInEra $ QueryInShelleyBasedEra sbe Api.QueryProtocolParameters
                return $ do
                  currentEra <- first QceUnsupportedNtcVersion eCurrentEra
                  systemStart <- first QceUnsupportedNtcVersion eSystemStart
                  eraHistory <- first QceUnsupportedNtcVersion eEraHistory
                  utxo <- first QueryEraMismatch =<< first QceUnsupportedNtcVersion eeUtxo
                  pp <- first QueryEraMismatch =<< first QceUnsupportedNtcVersion ePp
                  return (currentEra, systemStart, eraHistory, utxo, LedgerProtocolParameters pp)
            )
            >>= fromEitherCli . first (TxCmdQueryConvenienceError . AcqFailure)
            >>= fromEitherCli . first TxCmdQueryConvenienceError
        ProvidedTransactionContextInfo
          ( TransactionContext
              { systemStartSource
              , mustExtendSafeZone
              , eraHistoryFile
              , utxoFile
              , protocolParamsFile
              }
            ) -> do
            era <- fromEitherCli $ first TxCmdDeprecatedEra $ Exp.sbeToEra sbe
            fromExceptTCli $
              buildTransactionContext
                era
                systemStartSource
                mustExtendSafeZone
                eraHistoryFile
                utxoFile
                protocolParamsFile

    Refl <-
      testEquality nodeEra (convert txEra)
        & fromMaybeCli
          ( TxCmdTxSubmitErrorEraMismatch $
              EraMismatch{ledgerEraName = docToText $ pretty nodeEra, otherEraName = docToText $ pretty txEra}
          )

    aeo <- forEraMaybeEon nodeEra & fromMaybeCli (TxCmdAlonzoEraOnwardsRequired nodeEra)
    calculatePlutusScriptsCosts aeo systemStart eraHistory pparams txEraUtxo tx
   where
    calculatePlutusScriptsCosts
      :: AlonzoEraOnwards era
      -> SystemStart
      -> EraHistory
      -> LedgerProtocolParameters era
      -> UTxO era
      -> Tx era
      -> CIO e ()
    calculatePlutusScriptsCosts aeo systemStart eraHistory pparams txEraUtxo tx@(ShelleyTx sbe ledgerTx) = do
      let era' = toCardanoEra aeo

      let scriptHashes = collectPlutusScriptHashes aeo tx txEraUtxo

      executionUnitPrices <-
        fromMaybeCli TxCmdPParamExecutionUnitsNotAvailable $ getExecutionUnitPrices era' pparams

      let scriptExecUnitsMap =
            evaluateTransactionExecutionUnitsShelley
              sbe
              systemStart
              (toLedgerEpochInfo eraHistory)
              pparams
              txEraUtxo
              ledgerTx

      scriptCostOutput <-
        fromEitherCli . first TxCmdPlutusScriptCostErr $
          renderScriptCostsWithScriptHashesMap
            executionUnitPrices
            scriptHashes
            scriptExecUnitsMap
      case outputFile of
        Just file ->
          fromEitherIOCli . fmap (first TxCmdWriteFileError)
            $ writeLazyByteStringFile file
            $ encodePretty scriptCostOutput
        Nothing ->
          fromStdoutIOCli $ LBS.putStr (encodePretty scriptCostOutput)

buildTransactionContext
  :: Exp.Era era
  -> SystemStartOrGenesisFileSource
  -> MustExtendSafeZone
  -> File EraHistory In
  -> File (Some UTxO) In
  -> ProtocolParamsFile
  -> ExceptT
       TxCmdError
       IO
       (AnyCardanoEra, SystemStart, EraHistory, UTxO era, LedgerProtocolParameters era)
buildTransactionContext era systemStartOrGenesisFileSource mustUnsafeExtendSafeZone eraHistoryFile utxoFile protocolParamsFile =
  shelleyBasedEraConstraints (convert era) $ do
    ledgerPParams <-
      firstExceptT TxCmdProtocolParamsError
        $ obtainCommonConstraints era
        $ readProtocolParameters protocolParamsFile
    EraHistory interpreter <-
      onLeft (left . TxCmdTextEnvError)
        $ liftIO
        $ readFileTextEnvelope eraHistoryFile
    systemStart <- case systemStartOrGenesisFileSource of
      SystemStartLiteral systemStart -> return systemStart
      SystemStartFromGenesisFile (GenesisFile byronGenesisFile) -> do
        (byronGenesisData, _) <- firstExceptT TxCmdGenesisDataError $ Byron.readGenesisData byronGenesisFile
        let systemStartUTCTime = Byron.gdStartTime byronGenesisData
        return $ SystemStart systemStartUTCTime
    utxosBytes <- modifyError TxCmdUtxoFileError (ExceptT $ readByteStringFile utxoFile)
    utxos <- liftEither . first TxCmdUtxoJsonError $ Aeson.eitherDecodeStrict' utxosBytes
    let eraHistory = EraHistory $ case mustUnsafeExtendSafeZone of
          MustExtendSafeZone -> unsafeExtendSafeZone interpreter
          DoNotExtendSafeZone -> interpreter
    return
      ( AnyCardanoEra (convert era)
      , systemStart
      , eraHistory
      , utxos
      , LedgerProtocolParameters ledgerPParams
      )

runTransactionPolicyIdCmd
  :: Cmd.TransactionPolicyIdCmdArgs
  -> CIO e ()
runTransactionPolicyIdCmd
  Cmd.TransactionPolicyIdCmdArgs
    { scriptFile
    } =
    fromStdoutIOCli . Text.putStrLn . serialiseToRawBytesHexText =<< readAnyScriptHash scriptFile

-- ----------------------------------------------------------------------------
-- Other misc small commands
--

runTransactionHashScriptDataCmd
  :: ()
  => Cmd.TransactionHashScriptDataCmdArgs
  -> CIO e ()
runTransactionHashScriptDataCmd
  Cmd.TransactionHashScriptDataCmdArgs
    { scriptDataOrFile
    } = do
    d <- fromExceptTCli $ firstExceptT TxCmdScriptDataError $ readScriptDataOrFile scriptDataOrFile
    fromStdoutIOCli
      $ BS.putStrLn
      $ serialiseToRawBytesHex (hashScriptDataBytes d)

runTransactionTxIdCmd
  :: ()
  => Cmd.TransactionTxIdCmdArgs
  -> CIO e ()
runTransactionTxIdCmd
  Cmd.TransactionTxIdCmdArgs
    { inputTxBodyOrTxFile
    , outputFormat
    } = do
    txId <-
      case inputTxBodyOrTxFile of
        InputTxBodyFile (File txbodyFilePath) -> do
          txbodyFile <- runIO $ fileOrPipe txbodyFilePath
          IncompleteTxBody sbe (Exp.UnsignedTx ledgerTx) <-
            fromEitherIOCli . fmap (first TxCmdTextEnvError) $
              readFileTxBody txbodyFile
          return $ shelleyBasedEraConstraints sbe $ getTxIdShelley sbe (ledgerTx ^. L.bodyTxL)
        InputTxFile (File txFilePath) -> do
          txFile <- runIO $ fileOrPipe txFilePath
          InAnyShelleyBasedEra era (ShelleyTx _ ledgerTx) <-
            runIO (readFileTx txFile) >>= fromEitherCli . first TxCmdTextEnvError
          return $ shelleyBasedEraConstraints era $ getTxIdShelley era (ledgerTx ^. L.bodyTxL)

    fromStdoutIOCli $
      outputFormat
        & ( id
              . Vary.on (\FormatJson -> LBS.putStrLn $ Json.encodeJson $ TxSubmissionResult txId)
              . Vary.on (\FormatText -> BS.putStrLn $ serialiseToRawBytesHex txId)
              . Vary.on (\FormatYaml -> LBS.putStrLn $ Json.encodeYaml $ TxSubmissionResult txId)
              $ Vary.exhaustiveCase
          )

-- ----------------------------------------------------------------------------
-- Witness commands
--

runTransactionWitnessCmd
  :: ()
  => Cmd.TransactionWitnessCmdArgs
  -> ExceptT TxCmdError IO ()
runTransactionWitnessCmd
  Cmd.TransactionWitnessCmdArgs
    { txBodyFile = File txbodyFilePath
    , witnessSigningData
    , mNetworkId
    , outFile
    } = do
    txbodyFile <- liftIO $ fileOrPipe txbodyFilePath
    IncompleteTxBody sbe (Exp.UnsignedTx ledgerTx) <-
      firstExceptT TxCmdTextEnvError . newExceptT $
        readFileTxBody txbodyFile
    let ledgerTxBody = ledgerTx ^. L.bodyTxL
    someWit <-
      firstExceptT TxCmdReadWitnessSigningDataError
        . newExceptT
        $ readWitnessSigningData witnessSigningData
    witness <-
      case categoriseSomeSigningWitness someWit of
        -- Byron witnesses require the network ID. This can either be provided
        -- directly or derived from a provided Byron address.
        AByronWitness bootstrapWitData ->
          firstExceptT TxCmdBootstrapWitnessError . liftEither $
            mkShelleyBootstrapWitness sbe mNetworkId ledgerTxBody bootstrapWitData
        AShelleyKeyWitness skShelley ->
          pure $ makeShelleyKeyWitness' sbe ledgerTxBody skShelley

    firstExceptT TxCmdWriteFileError . newExceptT $
      writeTxWitnessFileTextEnvelope sbe outFile witness

runTransactionSignWitnessCmd
  :: ()
  => Cmd.TransactionSignWitnessCmdArgs
  -> ExceptT TxCmdError IO ()
runTransactionSignWitnessCmd
  Cmd.TransactionSignWitnessCmdArgs
    { txBodyFile = File txbodyFilePath
    , witnessFiles
    , outFile
    , isCborOutCanonical
    } = do
    txbodyFile <- liftIO $ fileOrPipe txbodyFilePath
    -- unwitnessed body
    IncompleteTxBody era (Exp.UnsignedTx ledgerTx) <-
      lift (readFileTxBody txbodyFile) & onLeft (left . TxCmdTextEnvError)
    witnesses <-
      sequence
        [ do
            InAnyShelleyBasedEra era' witness <-
              lift (readFileTxKeyWitness file)
                & onLeft (left . TxCmdTextEnvError)

            case testEquality era era' of
              Nothing ->
                left $
                  TxCmdWitnessEraMismatch
                    (AnyCardanoEra $ toCardanoEra era)
                    (AnyCardanoEra $ toCardanoEra era')
                    witnessFile
              Just Refl -> return witness
        | witnessFile@(WitnessFile file) <- witnessFiles
        ]

    let unsignedTxAsTx = ShelleyTx era ledgerTx
        tx = addWitnesses witnesses unsignedTxAsTx
    liftEither $ validateCanonicalSubTransactions isCborOutCanonical era tx
    modifyError TxCmdWriteFileError
      $ hoistIOEither
      $ if isCborOutCanonical == TxCborCanonical
        then writeTxFileTextEnvelopeCanonical era outFile tx
        else writeTxFileTextEnvelope era outFile tx

getExecutionUnitPrices :: CardanoEra era -> LedgerProtocolParameters era -> Maybe L.Prices
getExecutionUnitPrices cEra (LedgerProtocolParameters pp) =
  forEraInEonMaybe cEra $ \aeo ->
    alonzoEraOnwardsConstraints aeo $
      pp ^. L.ppPricesL

toTxOutInShelleyBasedEra
  :: forall era e
   . Exp.IsEra era
  => TxOutShelleyBasedEra
  -> CIO e (Exp.TxOut (Exp.LedgerEra era), Map.Map DataHash (L.Data (Exp.LedgerEra era)))
toTxOutInShelleyBasedEra (TxOutShelleyBasedEra addr' val' mDatumHash refScriptFp) = do
  let sbe = convert (Exp.useEra @era)
      addr = shelleyAddressInEra sbe addr'
  obtainCommonConstraints (Exp.useEra @era) $
    mkTxOut sbe addr val' mDatumHash refScriptFp
