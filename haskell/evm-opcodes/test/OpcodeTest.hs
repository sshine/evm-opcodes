{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module OpcodeTest where

import Prelude hiding (EQ, GT, LT)

import qualified Data.ByteString as BS
import Data.Char (isSpace)
import Data.DoubleWord (Word256)
import Data.Foldable (for_)
import Data.List (permutations, sort)
import Data.Maybe (isNothing, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Word (Word8)

import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Test.Hspec
import Test.Tasty.Hspec

import EVM.Opcode as Opcode
import EVM.Opcode.Labelled as L
import EVM.Opcode.Positional as P

import OpcodeGenerators

-- | The test suite exercises the full opcode set, so it targets ''Amsterdam'.
translateL :: [LabelledOpcode 'Amsterdam] -> Either TranslateError [PositionalOpcode 'Amsterdam]
translateL = L.translate

-- | 'toHex' at a fixed fork.
hexOf :: [Opcode 'Amsterdam] -> String
hexOf = toHex

-- | 'opcodeSize' at a fixed fork.
sizeOf :: Opcode 'Amsterdam -> Int
sizeOf = opcodeSize

-- | 'introducedIn' pinned to the latest fork, for use with literals.
forkOf :: Opcode 'Amsterdam -> Fork
forkOf = introducedIn

-- | 'availableIn' pinned to the latest fork, for use with literals.
availableAt :: Fork -> Opcode 'Amsterdam -> Bool
availableAt = availableIn

-- | 'validateFork' pinned to the latest fork, for use with literals.
validateFor :: Fork -> [Opcode 'Amsterdam] -> Either [(Int, Fork)] ()
validateFor = validateFork

-- | 'opcodeGas' with the opcode pinned, for use with literals.
gasOf :: Fork -> Opcode 'Amsterdam -> Maybe OpcodeGas
gasOf = opcodeGas

-- Property: Jump-free non-PUSH opcodes have size 1.
hprop_opcodeSize_1 :: Property
hprop_opcodeSize_1 = property $ do
  opcode <- forAll (genOpcode'1 :: Gen (Opcode 'Amsterdam))
  opcodeSize opcode === 1

-- Property: When n is 0-31, PUSH opcodes have size n + 2.
hprop_opcodeSize_PUSH :: Property
hprop_opcodeSize_PUSH = property $ do
  (n, k) <- forAll genWord256'
  opcodeSize (PUSH k) === n + 1 + 1

hprop_opcodeText_for_PUSH_matches :: Property
hprop_opcodeText_for_PUSH_matches = property $ do
  (n, k) <- forAll genWord256'
  let text = opcodeText (PUSH k :: Opcode 'Amsterdam)
      exp = "push" <> Text.pack (show (n + 1))
      got = Text.takeWhile (not . isSpace) text
  got === exp

hprop_opcodeName_unique :: Property
hprop_opcodeName_unique = property $ do
  opcode1 <- forAll genOpcode
  opcode2 <- forAll genOpcode
  if opcode1 == opcode2
    then opcodeName (opcodeSpec opcode1) === opcodeName (opcodeSpec opcode2)
    else opcodeName (opcodeSpec opcode1) /== opcodeName (opcodeSpec opcode2)

hprop_pack_readOp_inverses :: Property
hprop_pack_readOp_inverses = property $ do
  opcode1 <- forAll genOpcode
  let bytecode = pack [opcode1]

  -- Property: Opcodes are packed to /non-empty/ ByteStrings.
  (c, cs) <- evalMaybe (BS.uncons bytecode)

  -- Property: 'pack' and 'readOp' are inverses.
  opcode2 <- evalMaybe (readOp c cs)
  opcode1 === opcode2

-- Property: 'opcode1' covers all single-byte non-jump opcodes that 'readOp' handles.
-- Uses 'Bounded' on 'Word8' to enumerate all possible byte values, ensuring that
-- when new opcodes are added to 'readOp', they must also be added to 'opcode1'.
hprop_opcode1_complete :: Property
hprop_opcode1_complete = withTests 1 $ property $ do
  let readOpOpcodes =
        [ op
        | byte <- [minBound .. maxBound :: Word8]
        , Just op <- [readOp byte BS.empty]
        , opcodeSize op == 1
        , isNothing (jumpAnnot op)
        , isNothing (jumpdestAnnot op)
        ]
  sort (map Opcode.concrete opcode1) === sort readOpOpcodes

hprop_translate_LabelledOpcode :: Property
hprop_translate_LabelledOpcode = withTests 10000 $ property $ do
  labelledOpcodes <- forAll genLabelledOpcodes

  -- Property: Labelled opcodes, for which valid jumpdests occur, translate.
  positionalOpcodes <- evalEither (L.translate labelledOpcodes)

  -- Property: Translating labels to positions is structure-preserving.
  let pairs = zip labelledOpcodes positionalOpcodes
  fmap Opcode.concrete labelledOpcodes === fmap Opcode.concrete positionalOpcodes

  -- Property: For every positional jump the corresponding index in the translated
  -- bytecode is a JUMPDEST. FIXME: bytestring-0.11.0.0 has `indexMaybe` / `!?`.
  let positions = mapMaybe jumpAnnot positionalOpcodes
  let opcodes = P.translate positionalOpcodes
  let bytecode = Opcode.pack opcodes
  for_ (fromIntegral <$> positions) $ \pos ->
    [bytecode `BS.index` pos] === toBytes jumpdest

-- Negative tests to assert that broken labels don't cause infinite recursion

spec_EVM_Opcode_Labelled :: Spec
spec_EVM_Opcode_Labelled = do
  describe "translate" $ do
    it "handles empty lists" $
      translateL [] `shouldBe` Right []

    it "handles instructions without jumps" $ do
      translateL [STOP] `shouldBe` Right [STOP]
      translateL [PUSH 2, PUSH 2, ADD] `shouldBe` Right [PUSH 2, PUSH 2, ADD]

    it "handles empty labels" $
      translateL [JUMP "", JUMPDEST ""] `shouldBe` Right [JUMP 3, JUMPDEST 3]

    it "handles jumpdests with no pointers to it" $
      translateL [JUMPDEST "foo"] `shouldBe` Right [JUMPDEST 0]

    it "fails on jumps without destinations" $ do
      translateL [JUMP "off"] `shouldMissErr` ["off"]
      translateL [JUMPI "off"] `shouldMissErr` ["off"]
      translateL [JUMP "a", JUMPI "b"] `shouldMissErr` ["a", "b"]

      for_ (permutations [JUMP "a", JUMPDEST "a", JUMP "b"]) $
        \instructions -> translateL instructions `shouldMissErr` ["b"]

    it "fails on single duplicate destination" $
      translateL [JUMPDEST "foo", JUMPDEST "foo"] `shouldDupErr` ["foo"]

    it "fails on duplicate destination in presence of non-duplicate destination" $
      for_ (permutations [JUMPDEST "foo", JUMPDEST "foo", JUMPDEST "bar"]) $
        \instructions -> translateL instructions `shouldDupErr` ["foo"]

    it "fails on multiple duplicate destinations" $
      let instructions = [JUMPDEST "foo", JUMPDEST "bar", JUMPDEST "foo", JUMPDEST "bar"]
       in translateL instructions `shouldDupErr` ["bar", "foo"]

    it "fails and reports both jumps without destinations and duplicate destinations" $
      let instructions = [JUMP "foo", JUMPDEST "bar", JUMPDEST "bar"]
       in translateL instructions `shouldBe` Left (TranslateError ["foo"] ["bar"])

    it "fails and reports multiple jumps without destination and multiple duplicate destinations" $
      let instructions =
            [ JUMP "a"
            , JUMP "b"
            , JUMP "good"
            , JUMPI "c"
            , JUMPI "d"
            , JUMPI "good"
            , JUMPDEST "x"
            , JUMPDEST "x"
            , JUMPDEST "y"
            , JUMPDEST "y"
            , JUMPDEST "good"
            ]
          wildJumps = ["a", "b", "c", "d"]
          duplicateDests = ["x", "y"]
       in translateL instructions `shouldBe` Left (TranslateError wildJumps duplicateDests)

spec_Show_for_Opcode :: Spec
spec_Show_for_Opcode =
  describe "show" $ do
    -- 0s: Stop and Arithmetic Operations
    it "shows STOP" $ show' STOP `shouldBe` "STOP"
    it "shows ADD" $ show' ADD `shouldBe` "ADD"
    it "shows MUL" $ show' MUL `shouldBe` "MUL"
    it "shows SUB" $ show' SUB `shouldBe` "SUB"
    it "shows DIV" $ show' DIV `shouldBe` "DIV"
    it "shows SDIV" $ show' SDIV `shouldBe` "SDIV"
    it "shows MOD" $ show' MOD `shouldBe` "MOD"
    it "shows SMOD" $ show' SMOD `shouldBe` "SMOD"
    it "shows ADDMOD" $ show' ADDMOD `shouldBe` "ADDMOD"
    it "shows MULMOD" $ show' MULMOD `shouldBe` "MULMOD"
    it "shows EXP" $ show' EXP `shouldBe` "EXP"
    it "shows SIGNEXTEND" $ show' SIGNEXTEND `shouldBe` "SIGNEXTEND"

    -- 10s: Comparison & Bitwise Logic Operations
    it "shows LT" $ show' LT `shouldBe` "LT"
    it "shows GT" $ show' GT `shouldBe` "GT"
    it "shows SLT" $ show' SLT `shouldBe` "SLT"
    it "shows SGT" $ show' SGT `shouldBe` "SGT"
    it "shows EQ" $ show' EQ `shouldBe` "EQ"
    it "shows ISZERO" $ show' ISZERO `shouldBe` "ISZERO"
    it "shows AND" $ show' AND `shouldBe` "AND"
    it "shows OR" $ show' OR `shouldBe` "OR"
    it "shows XOR" $ show' XOR `shouldBe` "XOR"
    it "shows NOT" $ show' NOT `shouldBe` "NOT"
    it "shows BYTE" $ show' BYTE `shouldBe` "BYTE"
    it "shows SHL" $ show' SHL `shouldBe` "SHL"
    it "shows SHR" $ show' SHR `shouldBe` "SHR"
    it "shows SAR" $ show' SAR `shouldBe` "SAR"
    it "shows CLZ" $ show' CLZ `shouldBe` "CLZ"

    -- 20s: KECCAK256
    it "shows KECCAK256" $ show' KECCAK256 `shouldBe` "KECCAK256"

    -- 30s: Environmental Information
    it "shows ADDRESS" $ show' ADDRESS `shouldBe` "ADDRESS"
    it "shows BALANCE" $ show' BALANCE `shouldBe` "BALANCE"
    it "shows ORIGIN" $ show' ORIGIN `shouldBe` "ORIGIN"
    it "shows CALLER" $ show' CALLER `shouldBe` "CALLER"
    it "shows CALLVALUE" $ show' CALLVALUE `shouldBe` "CALLVALUE"
    it "shows CALLDATALOAD" $ show' CALLDATALOAD `shouldBe` "CALLDATALOAD"
    it "shows CALLDATASIZE" $ show' CALLDATASIZE `shouldBe` "CALLDATASIZE"
    it "shows CALLDATACOPY" $ show' CALLDATACOPY `shouldBe` "CALLDATACOPY"
    it "shows CODESIZE" $ show' CODESIZE `shouldBe` "CODESIZE"
    it "shows CODECOPY" $ show' CODECOPY `shouldBe` "CODECOPY"
    it "shows GASPRICE" $ show' GASPRICE `shouldBe` "GASPRICE"
    it "shows EXTCODESIZE" $ show' EXTCODESIZE `shouldBe` "EXTCODESIZE"
    it "shows EXTCODECOPY" $ show' EXTCODECOPY `shouldBe` "EXTCODECOPY"
    it "shows RETURNDATASIZE" $ show' RETURNDATASIZE `shouldBe` "RETURNDATASIZE"
    it "shows RETURNDATACOPY" $ show' RETURNDATACOPY `shouldBe` "RETURNDATACOPY"
    it "shows EXTCODEHASH" $ show' EXTCODEHASH `shouldBe` "EXTCODEHASH"

    -- 40s: Block Information
    it "shows BLOCKHASH" $ show' BLOCKHASH `shouldBe` "BLOCKHASH"
    it "shows COINBASE" $ show' COINBASE `shouldBe` "COINBASE"
    it "shows TIMESTAMP" $ show' TIMESTAMP `shouldBe` "TIMESTAMP"
    it "shows NUMBER" $ show' NUMBER `shouldBe` "NUMBER"
    it "shows PREVRANDAO" $ show' PREVRANDAO `shouldBe` "PREVRANDAO"
    it "shows GASLIMIT" $ show' GASLIMIT `shouldBe` "GASLIMIT"
    it "shows CHAINID" $ show' CHAINID `shouldBe` "CHAINID"
    it "shows SELFBALANCE" $ show' SELFBALANCE `shouldBe` "SELFBALANCE"
    it "shows BASEFEE" $ show' BASEFEE `shouldBe` "BASEFEE"
    it "shows BLOBHASH" $ show' BLOBHASH `shouldBe` "BLOBHASH"
    it "shows BLOBBASEFEE" $ show' BLOBBASEFEE `shouldBe` "BLOBBASEFEE"
    it "shows SLOTNUM" $ show' SLOTNUM `shouldBe` "SLOTNUM"

    -- 50s: Stack, Memory, Storage and Flow Operations
    it "shows POP" $ show' POP `shouldBe` "POP"
    it "shows MLOAD" $ show' MLOAD `shouldBe` "MLOAD"
    it "shows MSTORE" $ show' MSTORE `shouldBe` "MSTORE"
    it "shows MSTORE8" $ show' MSTORE8 `shouldBe` "MSTORE8"
    it "shows SLOAD" $ show' SLOAD `shouldBe` "SLOAD"
    it "shows SSTORE" $ show' SSTORE `shouldBe` "SSTORE"
    it "shows JUMP" $ show' (JUMP ()) `shouldBe` "JUMP ()"
    it "shows JUMPI" $ show' (JUMPI ()) `shouldBe` "JUMPI ()"
    it "shows PC" $ show' PC `shouldBe` "PC"
    it "shows MSIZE" $ show' MSIZE `shouldBe` "MSIZE"
    it "shows GAS" $ show' GAS `shouldBe` "GAS"
    it "shows JUMPDEST" $ show' (JUMPDEST ()) `shouldBe` "JUMPDEST ()"
    it "shows TLOAD" $ show' TLOAD `shouldBe` "TLOAD"
    it "shows TSTORE" $ show' TSTORE `shouldBe` "TSTORE"
    it "shows MCOPY" $ show' MCOPY `shouldBe` "MCOPY"

    -- 5f: PUSH0
    it "shows PUSH0" $ show' PUSH0 `shouldBe` "PUSH0"

    -- 60s & 70s: Push Operations
    for_ [0, 255, 256, 65535, 65536] $ \i ->
      it ("shows PUSH " <> show i) $ show' (PUSH i) `shouldBe` "PUSH " <> show i

    -- 80s: Duplication Operations (DUP)
    for_ [minBound .. maxBound] $ \nth -> do
      let i = fromEnum nth + 1
      it ("shows DUP" <> show i) $ show' (DUP nth) `shouldBe` ("DUP" <> show i)

    -- 90s: Exchange operations (SWAP)
    for_ [minBound .. maxBound] $ \nth -> do
      let i = fromEnum nth + 1
      it ("shows DUP" <> show i) $ show' (SWAP nth) `shouldBe` ("SWAP" <> show i)

    -- a0s: Logging Operations (LOG)
    for_ [minBound .. maxBound] $ \nth -> do
      let i = fromEnum nth
      it ("shows DUP" <> show i) $ show' (LOG nth) `shouldBe` ("LOG" <> show i)

    -- e0s: Extended Stack Operations
    it "shows DUPN 17" $ show' (DUPN 17) `shouldBe` "DUPN 17"
    it "shows SWAPN 108" $ show' (SWAPN 108) `shouldBe` "SWAPN 108"
    it "shows EXCHANGE 2 3" $ show' (EXCHANGE 2 3) `shouldBe` "EXCHANGE 2 3"

    -- f0s: System Operations
    it "shows CREATE" $ show' CREATE `shouldBe` "CREATE"
    it "shows CALL" $ show' CALL `shouldBe` "CALL"
    it "shows CALLCODE" $ show' CALLCODE `shouldBe` "CALLCODE"
    it "shows RETURN" $ show' RETURN `shouldBe` "RETURN"
    it "shows DELEGATECALL" $ show' DELEGATECALL `shouldBe` "DELEGATECALL"
    it "shows CREATE2" $ show' CREATE2 `shouldBe` "CREATE2"
    it "shows STATICCALL" $ show' STATICCALL `shouldBe` "STATICCALL"
    it "shows REVERT" $ show' REVERT `shouldBe` "REVERT"
    it "shows INVALID" $ show' INVALID `shouldBe` "INVALID"
    it "shows SELFDESTRUCT" $ show' SELFDESTRUCT `shouldBe` "SELFDESTRUCT"
 where
  show' :: Opcode 'Amsterdam -> String
  show' = show

shouldMissErr :: (Show b, Eq b) => Either TranslateError b -> [Label] -> Expectation
shouldMissErr x y = x `shouldBe` Left (TranslateError y [])

shouldDupErr :: (Show b, Eq b) => Either TranslateError b -> [Label] -> Expectation
shouldDupErr x y = x `shouldBe` Left (TranslateError [] y)

-- Assembly and disassembly test vectors for the extended stack operations
-- of EIP-8024, from its "Test Cases" section.
spec_EVM_Opcode_e0s :: Spec
spec_EVM_Opcode_e0s =
  describe "EIP-8024 assembly and disassembly" $ do
    it "assembles e680 as DUPN 17" $
      hexOf [DUPN 17] `shouldBe` "e680"
    it "assembles e7db as SWAPN 108" $
      hexOf [SWAPN 108] `shouldBe` "e7db"
    it "assembles e6805b as DUPN 17, JUMPDEST" $
      hexOf [DUPN 17, jumpdest] `shouldBe` "e6805b"
    it "assembles e89d as EXCHANGE 2 3" $
      hexOf [EXCHANGE 2 3] `shouldBe` "e89d"
    it "assembles e82f as EXCHANGE 1 19" $
      hexOf [EXCHANGE 1 19] `shouldBe` "e82f"
    it "assembles e850 as EXCHANGE 14 16" $
      hexOf [EXCHANGE 14 16] `shouldBe` "e850"
    it "assembles e851 as EXCHANGE 14 15" $
      hexOf [EXCHANGE 14 15] `shouldBe` "e851"

    it "DUPN, SWAPN and EXCHANGE have opcodeSize 2" $ do
      sizeOf (DUPN 17) `shouldBe` 2
      sizeOf (SWAPN 108) `shouldBe` 2
      sizeOf (EXCHANGE 2 3) `shouldBe` 2

    -- Immediates in the disallowed ranges are invalid instructions, so
    -- disassemblers decode them as INVALID and do not consume the next
    -- byte.
    it "disassembles e75b as INVALID_SWAPN, JUMPDEST" $ do
      readOp 0xe7 (BS.pack [0x5b]) `shouldBe` Nothing
      readOp 0x5b BS.empty `shouldBe` Just jumpdest
    it "disassembles e65f as INVALID_DUPN, PUSH0" $
      readOp 0xe6 (BS.pack [0x5f]) `shouldBe` Nothing
    it "disassembles e6605b as INVALID_DUPN, PUSH1 0x5b" $ do
      readOp 0xe6 (BS.pack [0x60]) `shouldBe` Nothing
      readOp 0x60 (BS.pack [0x5b]) `shouldBe` Just (PUSH 0x5b)
    it "disassembles e852 as INVALID_EXCHANGE, MSTORE" $
      readOp 0xe8 (BS.pack [0x52]) `shouldBe` Nothing

    -- An absent immediate reads as 0, matching the EVM's rule that code
    -- beyond its end reads as 0.
    it "decodes an absent immediate as 0" $
      readOp 0xe6 BS.empty `shouldBe` Just (DUPN 145)

-- Cross-language parity: this program's hex is produced by the Rust
-- evm_opcodes to_hex on the identical opcode list.
spec_toHex_parity_with_rust :: Spec
spec_toHex_parity_with_rust =
  describe "toHex parity with Rust" $
    it "produces the same hex for the parity program" $
      toHex parityProgram
        `shouldBe` ("5f60ff61010062010203809fa01e56575b5e6000004be680e7dbe89d" :: String)
 where
  parityProgram :: [Opcode 'Amsterdam]
  parityProgram =
    [ PUSH0
    , PUSH 255
    , PUSH 256
    , PUSH 66051
    , DUP1
    , SWAP16
    , LOG0
    , CLZ
    , jump
    , jumpi
    , jumpdest
    , MCOPY
    , PUSH 0
    , STOP
    , SLOTNUM
    , DUPN 17
    , SWAPN 108
    , EXCHANGE 2 3
    ]

-- | Fork classification and availability of opcodes.
spec_EVM_Opcode_Fork :: Spec
spec_EVM_Opcode_Fork =
  describe "fork availability" $ do
    it "classifies opcodes by the fork that introduced them" $ do
      forkOf STOP `shouldBe` Frontier
      forkOf SELFDESTRUCT `shouldBe` Frontier
      forkOf DELEGATECALL `shouldBe` Homestead
      forkOf RETURNDATASIZE `shouldBe` Byzantium
      forkOf REVERT `shouldBe` Byzantium
      forkOf STATICCALL `shouldBe` Byzantium
      forkOf SHL `shouldBe` Constantinople
      forkOf EXTCODEHASH `shouldBe` Constantinople
      forkOf CHAINID `shouldBe` Istanbul
      forkOf SELFBALANCE `shouldBe` Istanbul
      forkOf BASEFEE `shouldBe` London
      forkOf PUSH0 `shouldBe` Shanghai
      forkOf TLOAD `shouldBe` Cancun
      forkOf BLOBBASEFEE `shouldBe` Cancun
      forkOf CLZ `shouldBe` Osaka
      forkOf SLOTNUM `shouldBe` Amsterdam
      forkOf (DUPN 17) `shouldBe` Amsterdam
      forkOf (SWAPN 108) `shouldBe` Amsterdam
      forkOf (EXCHANGE 2 3) `shouldBe` Amsterdam

    it "is monotone in the fork" $ do
      availableAt Frontier STOP `shouldBe` True
      availableAt Frontier CLZ `shouldBe` False
      availableAt Osaka CLZ `shouldBe` True
      availableAt Cancun (DUPN 17) `shouldBe` False
      availableAt Amsterdam (DUPN 17) `shouldBe` True

    it "validates a program against a fork" $ do
      validateFor Cancun [PUSH0, MCOPY] `shouldBe` Right ()
      validateFor Cancun [PUSH0, CLZ] `shouldBe` Left [(1, Osaka)]
      validateFor Shanghai [CLZ, SLOTNUM] `shouldBe` Left [(0, Osaka), (1, Amsterdam)]
      validateFor Amsterdam [CLZ, DUPN 17, SLOTNUM] `shouldBe` Right ()

    it "keeps renamed opcodes as timeless aliases" $ do
      (SHA3 :: Opcode 'Amsterdam) `shouldBe` KECCAK256
      (DIFFICULTY :: Opcode 'Amsterdam) `shouldBe` PREVRANDAO
      (SUICIDE :: Opcode 'Amsterdam) `shouldBe` SELFDESTRUCT

-- | Static gas costs per fork.
spec_EVM_Opcode_Gas :: Spec
spec_EVM_Opcode_Gas =
  describe "opcodeGas" $ do
    it "prices fork-invariant opcodes" $ do
      gasOf Frontier ADD `shouldBe` Just (Fixed 3)
      gasOf Frontier (JUMPDEST ()) `shouldBe` Just (Fixed 1)
      gasOf Osaka CLZ `shouldBe` Just (Fixed 3)
      gasOf Amsterdam SLOTNUM `shouldBe` Just (Fixed 2)
      gasOf Amsterdam (DUPN 17) `shouldBe` Just (Fixed 3)

    it "follows the fork's gas schedule" $ do
      gasOf Frontier SLOAD `shouldBe` Just (Fixed 50)
      gasOf Tangerine SLOAD `shouldBe` Just (Fixed 200)
      gasOf Istanbul SLOAD `shouldBe` Just (Fixed 800)
      gasOf Berlin SLOAD `shouldBe` Just (WarmCold 100 2100)
      gasOf Frontier CALL `shouldBe` Just (Fixed 40)
      gasOf Tangerine CALL `shouldBe` Just (Fixed 700)
      gasOf Berlin CALL `shouldBe` Just (WarmCold 100 2600)
      gasOf Frontier BALANCE `shouldBe` Just (Fixed 20)
      gasOf Tangerine BALANCE `shouldBe` Just (Fixed 400)
      gasOf Istanbul BALANCE `shouldBe` Just (Fixed 700)
      gasOf Berlin BALANCE `shouldBe` Just (WarmCold 100 2600)
      gasOf Frontier SELFDESTRUCT `shouldBe` Just (Fixed 0)
      gasOf Tangerine SELFDESTRUCT `shouldBe` Just (Fixed 5000)

    it "has no cost before the opcode exists" $ do
      gasOf Cancun CLZ `shouldBe` Nothing
      gasOf Osaka (DUPN 17) `shouldBe` Nothing

    it "marks storage-dependent cost as dynamic" $
      gasOf Amsterdam SSTORE `shouldBe` Just Dynamic
