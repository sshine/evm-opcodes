{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- |
-- Module: EVM.Opcode.Internal
-- Copyright: 2018-2026 Simon Shine
-- Maintainer: Simon Shine <simon@simonshine.dk>
-- License: MIT
--
-- This module exposes the 'Opcode'' abstract type.

module EVM.Opcode.Internal where

import Control.Monad (void)
import Data.Bits (shift, xor)
import Data.DoubleWord (Word256)
import Data.Kind (Constraint)
import qualified Data.List as List
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Word (Word8)
import GHC.TypeLits (ErrorMessage (..), Nat, TypeError)
import GHC.TypeNats (type (<=?))
import Prelude hiding (EQ, GT, LT)

-- | A hard fork of Ethereum, in chronological order.
--
-- The execution-layer forks that changed the EVM opcode set or its
-- semantics. Difficulty-bomb-only forks (Muir Glacier, Arrow Glacier, Gray
-- Glacier) and the DAO fork are omitted.
data Fork
  = Frontier
  | Homestead
  | Tangerine
  | Spurious
  | Byzantium
  | Constantinople
  | Petersburg
  | Istanbul
  | Berlin
  | London
  | Paris
  | Shanghai
  | Cancun
  | Prague
  | Osaka
  | Amsterdam
  deriving (Eq, Ord, Enum, Bounded, Show)


-- | The chronological position of a fork.
type family ForkOrd (f :: Fork) :: Nat where
  ForkOrd 'Frontier       = 0
  ForkOrd 'Homestead      = 1
  ForkOrd 'Tangerine      = 2
  ForkOrd 'Spurious       = 3
  ForkOrd 'Byzantium      = 4
  ForkOrd 'Constantinople = 5
  ForkOrd 'Petersburg     = 6
  ForkOrd 'Istanbul       = 7
  ForkOrd 'Berlin         = 8
  ForkOrd 'London         = 9
  ForkOrd 'Paris          = 10
  ForkOrd 'Shanghai       = 11
  ForkOrd 'Cancun         = 12
  ForkOrd 'Prague         = 13
  ForkOrd 'Osaka          = 14
  ForkOrd 'Amsterdam      = 15

-- | @AtLeast need have@ holds when fork @have@ is @need@ or later. It is the
-- constructor constraint that gates an opcode on the targeted fork, e.g.
-- 'CLZ' requires @AtLeast 'Osaka f@.
type AtLeast (need :: Fork) (have :: Fork) =
  ForkCheck (ForkOrd need <=? ForkOrd have) need have

-- | The constraint-level check behind 'AtLeast': it reduces to @()@ when
-- the targeted fork is recent enough and to a readable 'TypeError'
-- otherwise.
type family ForkCheck (ok :: Bool) (need :: Fork) (have :: Fork) :: Constraint where
  ForkCheck 'True _ _ = ()
  ForkCheck 'False need have =
    TypeError
      ( 'Text "This opcode was introduced in " :<>: ShowType need
          :<>: 'Text ", but the targeted fork is " :<>: ShowType have
      )

-- | An 'Opcode'' is an Ethereum VM Opcode with parameterised jumps.
--
-- The @f@ parameter is the targeted hard fork. An opcode can only be
-- constructed when the targeted fork has it: @'Opcode'' 'Osaka' ()@ accepts
-- 'CLZ', while @'Opcode'' 'Cancun' ()@ does not. Availability is monotone:
-- an opcode introduced in an earlier fork is available in every later fork.
--
-- For a plain opcode using the basic EVM stack-based jumps, use
-- 'EVM.Opcode.Opcode' instead.
--
-- This type is used for defining and translating from annotated opcodes, e.g.
-- with labelled jumps.
data Opcode' (f :: Fork) j where
  -- 0s: Stop and Arithmetic Operations
  STOP :: Opcode' f j              -- ^ 0x00
  ADD :: Opcode' f j               -- ^ 0x01
  MUL :: Opcode' f j               -- ^ 0x02
  SUB :: Opcode' f j               -- ^ 0x03
  DIV :: Opcode' f j               -- ^ 0x04
  SDIV :: Opcode' f j              -- ^ 0x05
  MOD :: Opcode' f j               -- ^ 0x06
  SMOD :: Opcode' f j              -- ^ 0x07
  ADDMOD :: Opcode' f j            -- ^ 0x08
  MULMOD :: Opcode' f j            -- ^ 0x09
  EXP :: Opcode' f j               -- ^ 0x0a
  SIGNEXTEND :: Opcode' f j        -- ^ 0x0b

  -- 10s: Comparison & Bitwise Logic Operations
  LT :: Opcode' f j                -- ^ 0x10
  GT :: Opcode' f j                -- ^ 0x11
  SLT :: Opcode' f j               -- ^ 0x12
  SGT :: Opcode' f j               -- ^ 0x13
  EQ :: Opcode' f j                -- ^ 0x14
  ISZERO :: Opcode' f j            -- ^ 0x15
  AND :: Opcode' f j               -- ^ 0x16
  OR :: Opcode' f j                -- ^ 0x17
  XOR :: Opcode' f j               -- ^ 0x18
  NOT :: Opcode' f j               -- ^ 0x19
  BYTE :: Opcode' f j              -- ^ 0x1a
  SHL :: AtLeast 'Constantinople f => Opcode' f j  -- ^ 0x1b, https://eips.ethereum.org/EIPS/eip-145
  SHR :: AtLeast 'Constantinople f => Opcode' f j  -- ^ 0x1c, https://eips.ethereum.org/EIPS/eip-145
  SAR :: AtLeast 'Constantinople f => Opcode' f j  -- ^ 0x1d, https://eips.ethereum.org/EIPS/eip-145
  CLZ :: AtLeast 'Osaka f => Opcode' f j           -- ^ 0x1e, https://eips.ethereum.org/EIPS/eip-7939

  -- 20s: KECCAK256
  KECCAK256 :: Opcode' f j         -- ^ 0x20, https://eips.ethereum.org/EIPS/eip-1803

  -- 30s: Environmental Information
  ADDRESS :: Opcode' f j           -- ^ 0x30
  BALANCE :: Opcode' f j           -- ^ 0x31
  ORIGIN :: Opcode' f j            -- ^ 0x32
  CALLER :: Opcode' f j            -- ^ 0x33
  CALLVALUE :: Opcode' f j         -- ^ 0x34
  CALLDATALOAD :: Opcode' f j      -- ^ 0x35
  CALLDATASIZE :: Opcode' f j      -- ^ 0x36
  CALLDATACOPY :: Opcode' f j      -- ^ 0x37
  CODESIZE :: Opcode' f j          -- ^ 0x38
  CODECOPY :: Opcode' f j          -- ^ 0x39
  GASPRICE :: Opcode' f j          -- ^ 0x3a
  EXTCODESIZE :: Opcode' f j       -- ^ 0x3b
  EXTCODECOPY :: Opcode' f j       -- ^ 0x3c
  RETURNDATASIZE :: AtLeast 'Byzantium f => Opcode' f j  -- ^ 0x3d, https://eips.ethereum.org/EIPS/eip-211
  RETURNDATACOPY :: AtLeast 'Byzantium f => Opcode' f j  -- ^ 0x3e, https://eips.ethereum.org/EIPS/eip-211
  EXTCODEHASH :: AtLeast 'Constantinople f => Opcode' f j  -- ^ 0x3f, https://eips.ethereum.org/EIPS/eip-1052

  -- 40s: Block Information
  BLOCKHASH :: Opcode' f j         -- ^ 0x40
  COINBASE :: Opcode' f j          -- ^ 0x41
  TIMESTAMP :: Opcode' f j         -- ^ 0x42
  NUMBER :: Opcode' f j            -- ^ 0x43
  PREVRANDAO :: Opcode' f j        -- ^ 0x44, https://eips.ethereum.org/EIPS/eip-4399
  GASLIMIT :: Opcode' f j          -- ^ 0x45
  CHAINID :: AtLeast 'Istanbul f => Opcode' f j    -- ^ 0x46, https://eips.ethereum.org/EIPS/eip-1344
  SELFBALANCE :: AtLeast 'Istanbul f => Opcode' f j  -- ^ 0x47, https://eips.ethereum.org/EIPS/eip-1884
  BASEFEE :: AtLeast 'London f => Opcode' f j      -- ^ 0x48, https://eips.ethereum.org/EIPS/eip-3198
  BLOBHASH :: AtLeast 'Cancun f => Opcode' f j     -- ^ 0x49, https://eips.ethereum.org/EIPS/eip-4844
  BLOBBASEFEE :: AtLeast 'Cancun f => Opcode' f j  -- ^ 0x4a, https://eips.ethereum.org/EIPS/eip-7516
  SLOTNUM :: AtLeast 'Amsterdam f => Opcode' f j   -- ^ 0x4b, https://eips.ethereum.org/EIPS/eip-7843

  -- 50s: Stack, Memory, Storage and Flow Operations
  POP :: Opcode' f j               -- ^ 0x50
  MLOAD :: Opcode' f j             -- ^ 0x51
  MSTORE :: Opcode' f j            -- ^ 0x52
  MSTORE8 :: Opcode' f j           -- ^ 0x53
  SLOAD :: Opcode' f j             -- ^ 0x54
  SSTORE :: Opcode' f j            -- ^ 0x55
  JUMP :: j -> Opcode' f j         -- ^ 0x56
  JUMPI :: j -> Opcode' f j        -- ^ 0x57
  PC :: Opcode' f j                -- ^ 0x58
  MSIZE :: Opcode' f j             -- ^ 0x59
  GAS :: Opcode' f j               -- ^ 0x5a
  JUMPDEST :: j -> Opcode' f j     -- ^ 0x5b
  TLOAD :: AtLeast 'Cancun f => Opcode' f j        -- ^ 0x5c, https://eips.ethereum.org/EIPS/eip-1153
  TSTORE :: AtLeast 'Cancun f => Opcode' f j       -- ^ 0x5d, https://eips.ethereum.org/EIPS/eip-1153
  MCOPY :: AtLeast 'Cancun f => Opcode' f j        -- ^ 0x5e, https://eips.ethereum.org/EIPS/eip-5656

  -- 5f, 60s & 70s: Push Operations
  PUSH0 :: AtLeast 'Shanghai f => Opcode' f j      -- ^ 0x5f, https://eips.ethereum.org/EIPS/eip-3855
  PUSH :: !Word256 -> Opcode' f j  -- ^ 0x60 - 0x7f (PUSH1 - PUSH32)

  -- 80s: Duplication Operations (DUP)
  DUP :: !Ord16 -> Opcode' f j     -- ^ 0x80 - 0x8f ('DUP1' - 'DUP16')

  -- 90s: Exchange operations (SWAP)
  SWAP :: !Ord16 -> Opcode' f j    -- ^ 0x90 - 0x9f ('SWAP1' - 'SWAP16')

  -- a0s: Logging Operations
  LOG :: !Ord5 -> Opcode' f j      -- ^ 0xa0 - 0xa4 ('LOG0' - 'LOG4')

  -- e0s: Extended Stack Operations
  DUPN :: AtLeast 'Amsterdam f => !Word8 -> Opcode' f j  -- ^ 0xe6, https://eips.ethereum.org/EIPS/eip-8024 ('DUPN' 17 - 235)
  SWAPN :: AtLeast 'Amsterdam f => !Word8 -> Opcode' f j  -- ^ 0xe7, https://eips.ethereum.org/EIPS/eip-8024 ('SWAPN' 17 - 235)
  EXCHANGE :: AtLeast 'Amsterdam f => !Word8 -> !Word8 -> Opcode' f j  -- ^ 0xe8, https://eips.ethereum.org/EIPS/eip-8024 ('EXCHANGE' n m, n < m, n + m <= 30)

  -- f0s: System Operations
  CREATE :: Opcode' f j            -- ^ 0xf0
  CALL :: Opcode' f j              -- ^ 0xf1
  CALLCODE :: Opcode' f j          -- ^ 0xf2
  RETURN :: Opcode' f j            -- ^ 0xf3
  DELEGATECALL :: AtLeast 'Homestead f => Opcode' f j  -- ^ 0xf4, https://eips.ethereum.org/EIPS/eip-7
  CREATE2 :: Opcode' f j           -- ^ 0xf5, https://eips.ethereum.org/EIPS/eip-1014
  STATICCALL :: AtLeast 'Byzantium f => Opcode' f j    -- ^ 0xfa
  REVERT :: AtLeast 'Byzantium f => Opcode' f j        -- ^ 0xfd, https://eips.ethereum.org/EIPS/eip-140
  INVALID :: Opcode' f j           -- ^ 0xfe, https://eips.ethereum.org/EIPS/eip-141
  SELFDESTRUCT :: Opcode' f j      -- ^ 0xff, https://eips.ethereum.org/EIPS/eip-6, https://eips.ethereum.org/EIPS/eip-6780, https://eips.ethereum.org/EIPS/eip-8246

deriving instance Eq j => Eq (Opcode' f j)
deriving instance Ord j => Ord (Opcode' f j)
deriving instance Functor (Opcode' f)

-- | Convert any @'Opcode'' f a@ into an @'Opcode'' f ()@.
concrete :: Opcode' f a -> Opcode' f ()
concrete = void

-- | Extract the @a@ from a @'JUMP' a@ or a @'JUMPI' a@.
jumpAnnot :: Opcode' f a -> Maybe a
jumpAnnot = \case
  JUMP a -> Just a
  JUMPI a -> Just a
  _ -> Nothing

-- | Extract the @a@ from a @'JUMPDEST' a@.
jumpdestAnnot :: Opcode' f a -> Maybe a
jumpdestAnnot = \case
  JUMPDEST a -> Just a
  _ -> Nothing

-- | Convert an 'Ord5' or an 'Ord16' to a 'Word8'.
toWord8 :: Enum e => e -> Word8
toWord8 = fromIntegral . fromEnum

-- | Convert a 'Word8' to an 'Ord5' or an 'Ord16'.
fromWord8 :: Enum e => Word8 -> e
fromWord8 = toEnum . fromIntegral

-- | Convenience type of cardinality 5 for 'LOG'.
data Ord5
  = Ord5_0
  | Ord5_1
  | Ord5_2
  | Ord5_3
  | Ord5_4
  deriving (Eq, Ord, Enum, Bounded)

-- | Convenience type of cardinality 16 for 'DUP' and 'SWAP'.
data Ord16
  = Ord16_1
  | Ord16_2
  | Ord16_3
  | Ord16_4
  | Ord16_5
  | Ord16_6
  | Ord16_7
  | Ord16_8
  | Ord16_9
  | Ord16_10
  | Ord16_11
  | Ord16_12
  | Ord16_13
  | Ord16_14
  | Ord16_15
  | Ord16_16
  deriving (Eq, Ord, Enum, Bounded)

-- | An 'OpcodeSpec' for a given 'EVM.Opcode.Opcode' contains the numeric
-- encoding of the opcode, the number of items that this opcode removes
-- from the stack (α), and the number of items added to the stack (δ).
-- These values are documented in the Ethereum Yellow Paper.
--
-- Examples of 'OpcodeSpec's:
--
-- > --         Hex  α δ
-- > OpcodeSpec 0x01 2 1 "add"
-- > OpcodeSpec 0x60 0 1 "push1 255"
-- > OpcodeSpec 0x61 0 1 "push2 256"
data OpcodeSpec = OpcodeSpec
  { opcodeEncoding :: !Word8 -- ^ Numeric encoding of opcode
  , opcodeAlpha    :: !Word8 -- ^ Number of items opcode places on stack (α)
  , opcodeDelta    :: !Word8 -- ^ Number of items opcode removes from stack (δ)
  , opcodeName     :: !Text  -- ^ Printable name for opcode, e.g. @"add"@
  } deriving (Eq, Show)

-- | Given an 'Opcode'', produce its 'OpcodeSpec'.
--
-- For 'DUP', 'SWAP' and 'LOG' this depends on the specific variant, and for
-- 'PUSH' it depends on the size of the constant being pushed.
opcodeSpec :: Opcode' f j -> OpcodeSpec
opcodeSpec opcode = case opcode of
  -- 0s: Stop and Arithmetic Operations
  --                   Hex  α δ
  STOP       -> OpcodeSpec 0x00 0 0 "stop"
  ADD        -> OpcodeSpec 0x01 2 1 "add"
  MUL        -> OpcodeSpec 0x02 2 1 "mul"
  SUB        -> OpcodeSpec 0x03 2 1 "sub"
  DIV        -> OpcodeSpec 0x04 2 1 "div"
  SDIV       -> OpcodeSpec 0x05 2 1 "sdiv"
  MOD        -> OpcodeSpec 0x06 2 1 "mod"
  SMOD       -> OpcodeSpec 0x07 2 1 "smod"
  ADDMOD     -> OpcodeSpec 0x08 3 1 "addmod"
  MULMOD     -> OpcodeSpec 0x09 3 1 "mulmod"
  EXP        -> OpcodeSpec 0x0a 2 1 "exp"
  SIGNEXTEND -> OpcodeSpec 0x0b 2 1 "signextend"

  -- 10s: Comparison & Bitwise Logic Operations
  --                Hex  α δ
  LT         -> OpcodeSpec 0x10 2 1 "lt"
  GT         -> OpcodeSpec 0x11 2 1 "gt"
  SLT        -> OpcodeSpec 0x12 2 1 "slt"
  SGT        -> OpcodeSpec 0x13 2 1 "sgt"
  EQ         -> OpcodeSpec 0x14 2 1 "eq"
  ISZERO     -> OpcodeSpec 0x15 1 1 "iszero"
  AND        -> OpcodeSpec 0x16 2 1 "and"
  OR         -> OpcodeSpec 0x17 2 1 "or"
  XOR        -> OpcodeSpec 0x18 2 1 "xor"
  NOT        -> OpcodeSpec 0x19 1 1 "not"
  BYTE       -> OpcodeSpec 0x1a 2 1 "byte"
  SHL        -> OpcodeSpec 0x1b 2 1 "shl"
  SHR        -> OpcodeSpec 0x1c 2 1 "shr"
  SAR        -> OpcodeSpec 0x1d 2 1 "sar"
  CLZ        -> OpcodeSpec 0x1e 1 1 "clz"

  -- 20s: KECCAK256
  --               Hex  α δ
  KECCAK256  -> OpcodeSpec 0x20 2 1 "keccak256"

  -- 30s: Environmental Information
  --     Opcode            Hex  α δ
  ADDRESS        -> OpcodeSpec 0x30 0 1 "address"
  BALANCE        -> OpcodeSpec 0x31 1 1 "balance"
  ORIGIN         -> OpcodeSpec 0x32 0 1 "origin"
  CALLER         -> OpcodeSpec 0x33 0 1 "caller"
  CALLVALUE      -> OpcodeSpec 0x34 0 1 "callvalue"
  CALLDATALOAD   -> OpcodeSpec 0x35 1 1 "calldataload"
  CALLDATASIZE   -> OpcodeSpec 0x36 0 1 "calldatasize"
  CALLDATACOPY   -> OpcodeSpec 0x37 3 0 "calldatacopy"
  CODESIZE       -> OpcodeSpec 0x38 0 1 "codesize"
  CODECOPY       -> OpcodeSpec 0x39 3 0 "codecopy"
  GASPRICE       -> OpcodeSpec 0x3a 0 1 "gasprice"
  EXTCODESIZE    -> OpcodeSpec 0x3b 1 1 "extcodesize"
  EXTCODECOPY    -> OpcodeSpec 0x3c 4 0 "extcodecopy"
  RETURNDATASIZE -> OpcodeSpec 0x3d 0 1 "returndatasize"
  RETURNDATACOPY -> OpcodeSpec 0x3e 3 0 "returndatacopy"
  EXTCODEHASH    -> OpcodeSpec 0x3f 1 1 "extcodehash"

  -- 40s: Block Information
  --                    Hex  α δ
  BLOCKHASH      -> OpcodeSpec 0x40 1 1 "blockhash"
  COINBASE       -> OpcodeSpec 0x41 0 1 "coinbase"
  TIMESTAMP      -> OpcodeSpec 0x42 0 1 "timestamp"
  NUMBER         -> OpcodeSpec 0x43 0 1 "number"
  PREVRANDAO     -> OpcodeSpec 0x44 0 1 "prevrandao"
  GASLIMIT       -> OpcodeSpec 0x45 0 1 "gaslimit"
  CHAINID        -> OpcodeSpec 0x46 0 1 "chainid"
  SELFBALANCE    -> OpcodeSpec 0x47 0 1 "selfbalance"
  BASEFEE        -> OpcodeSpec 0x48 0 1 "basefee"
  BLOBHASH       -> OpcodeSpec 0x49 1 1 "blobhash"
  BLOBBASEFEE    -> OpcodeSpec 0x4a 0 1 "blobbasefee"
  SLOTNUM        -> OpcodeSpec 0x4b 0 1 "slotnum"

  -- 50s: Stack, Memory, Storage and Flow Operations
  --                    Hex  α δ
  POP            -> OpcodeSpec 0x50 1 0 "pop"
  MLOAD          -> OpcodeSpec 0x51 1 1 "mload"
  MSTORE         -> OpcodeSpec 0x52 2 0 "mstore"
  MSTORE8        -> OpcodeSpec 0x53 2 0 "mstore8"
  SLOAD          -> OpcodeSpec 0x54 1 1 "sload"
  SSTORE         -> OpcodeSpec 0x55 2 0 "sstore"
  JUMP{}         -> OpcodeSpec 0x56 1 0 "jump"
  JUMPI{}        -> OpcodeSpec 0x57 2 0 "jumpi"
  PC             -> OpcodeSpec 0x58 0 1 "pc"
  MSIZE          -> OpcodeSpec 0x59 0 1 "msize"
  GAS            -> OpcodeSpec 0x5a 0 1 "gas"
  JUMPDEST{}     -> OpcodeSpec 0x5b 0 0 "jumpdest"
  TLOAD          -> OpcodeSpec 0x5c 1 1 "tload"
  TSTORE         -> OpcodeSpec 0x5d 2 0 "tstore"
  MCOPY          -> OpcodeSpec 0x5e 3 0 "mcopy"

  -- 5f, 60s & 70s: Push Operations
  PUSH0          -> OpcodeSpec 0x5f 0 1 "push0"
  PUSH n ->
    let (pushHex, pushConst) = push' n
    in OpcodeSpec { opcodeEncoding = pushHex
                  , opcodeAlpha    = 0
                  , opcodeDelta    = 1
                  , opcodeName     = Text.concat
                    [ "push"
                    , Text.pack (show (List.length pushConst))
                    , " "
                    , Text.pack (show n) ]
                  }

  -- 80s: Duplication Operations (DUP)
  DUP i ->
    let wi = toWord8 i
    in OpcodeSpec { opcodeEncoding = 0x80 + wi
                  , opcodeAlpha    = wi + 1
                  , opcodeDelta    = wi + 2
                  , opcodeName     = "dup" <> Text.pack (show (wi + 1))
                  }

  -- 90s: Exchange operations (SWAP)
  SWAP i ->
    let wi = toWord8 i
    in OpcodeSpec { opcodeEncoding = 0x90 + wi
                  , opcodeAlpha    = wi + 1
                  , opcodeDelta    = wi + 1
                  , opcodeName     = "swap" <> Text.pack (show (wi + 1))
                  }

  -- a0s: Logging Operations (LOG)
  LOG i ->
    let wi = toWord8 i
    in OpcodeSpec { opcodeEncoding = 0xa0 + wi
                  , opcodeAlpha    = wi + 2
                  , opcodeDelta    = 0
                  , opcodeName     = "log" <> Text.pack (show wi)
                  }

  -- e0s: Extended Stack Operations
  DUPN n ->
    OpcodeSpec { opcodeEncoding = 0xe6
               , opcodeAlpha    = n
               , opcodeDelta    = n + 1
               , opcodeName     = "dupn " <> Text.pack (show n)
               }
  SWAPN n ->
    OpcodeSpec { opcodeEncoding = 0xe7
               , opcodeAlpha    = n + 1
               , opcodeDelta    = n + 1
               , opcodeName     = "swapn " <> Text.pack (show n)
               }
  EXCHANGE n m ->
    OpcodeSpec { opcodeEncoding = 0xe8
               , opcodeAlpha    = m + 1
               , opcodeDelta    = m + 1
               , opcodeName     = "exchange " <> Text.pack (show n) <> " " <> Text.pack (show m)
               }

  -- f0s: System Operations
  --                      Hex  α δ
  CREATE       -> OpcodeSpec 0xf0 3 1 "create"
  CALL         -> OpcodeSpec 0xf1 7 1 "call"
  CALLCODE     -> OpcodeSpec 0xf2 7 1 "callcode"
  RETURN       -> OpcodeSpec 0xf3 2 0 "return"
  DELEGATECALL -> OpcodeSpec 0xf4 6 1 "delegatecall"
  CREATE2      -> OpcodeSpec 0xf5 4 1 "create2"
  STATICCALL   -> OpcodeSpec 0xfa 6 1 "staticcall"
  REVERT       -> OpcodeSpec 0xfd 2 0 "revert"
  INVALID      -> OpcodeSpec 0xfe 0 0 "invalid" -- α, δ are ∅
  SELFDESTRUCT -> OpcodeSpec 0xff 1 0 "selfdestruct"

-- | The hard fork that introduced an opcode.
--
-- Availability is monotone: an opcode introduced in a fork is available in
-- every later fork. This is the value-level counterpart of the 'AtLeast'
-- constraint that gates the constructors, and is exhaustive so that adding
-- an opcode forces a decision about when it was introduced.
introducedIn :: Opcode' f j -> Fork
introducedIn opcode = case opcode of
  -- Frontier
  STOP -> Frontier
  ADD -> Frontier
  MUL -> Frontier
  SUB -> Frontier
  DIV -> Frontier
  SDIV -> Frontier
  MOD -> Frontier
  SMOD -> Frontier
  ADDMOD -> Frontier
  MULMOD -> Frontier
  EXP -> Frontier
  SIGNEXTEND -> Frontier
  LT -> Frontier
  GT -> Frontier
  SLT -> Frontier
  SGT -> Frontier
  EQ -> Frontier
  ISZERO -> Frontier
  AND -> Frontier
  OR -> Frontier
  XOR -> Frontier
  NOT -> Frontier
  BYTE -> Frontier
  KECCAK256 -> Frontier
  ADDRESS -> Frontier
  BALANCE -> Frontier
  ORIGIN -> Frontier
  CALLER -> Frontier
  CALLVALUE -> Frontier
  CALLDATALOAD -> Frontier
  CALLDATASIZE -> Frontier
  CALLDATACOPY -> Frontier
  CODESIZE -> Frontier
  CODECOPY -> Frontier
  GASPRICE -> Frontier
  EXTCODESIZE -> Frontier
  EXTCODECOPY -> Frontier
  BLOCKHASH -> Frontier
  COINBASE -> Frontier
  TIMESTAMP -> Frontier
  NUMBER -> Frontier
  PREVRANDAO -> Frontier
  GASLIMIT -> Frontier
  POP -> Frontier
  MLOAD -> Frontier
  MSTORE -> Frontier
  MSTORE8 -> Frontier
  SLOAD -> Frontier
  SSTORE -> Frontier
  JUMP _ -> Frontier
  JUMPI _ -> Frontier
  PC -> Frontier
  MSIZE -> Frontier
  GAS -> Frontier
  JUMPDEST _ -> Frontier
  PUSH _ -> Frontier
  DUP _ -> Frontier
  SWAP _ -> Frontier
  LOG _ -> Frontier
  CREATE -> Frontier
  CALL -> Frontier
  CALLCODE -> Frontier
  RETURN -> Frontier
  CREATE2 -> Frontier
  INVALID -> Frontier
  SELFDESTRUCT -> Frontier

  -- Homestead
  DELEGATECALL -> Homestead

  -- Byzantium
  RETURNDATASIZE -> Byzantium
  RETURNDATACOPY -> Byzantium
  STATICCALL -> Byzantium
  REVERT -> Byzantium

  -- Constantinople
  SHL -> Constantinople
  SHR -> Constantinople
  SAR -> Constantinople
  EXTCODEHASH -> Constantinople

  -- Istanbul
  CHAINID -> Istanbul
  SELFBALANCE -> Istanbul

  -- London
  BASEFEE -> London

  -- Shanghai
  PUSH0 -> Shanghai

  -- Cancun
  TLOAD -> Cancun
  TSTORE -> Cancun
  MCOPY -> Cancun
  BLOBHASH -> Cancun
  BLOBBASEFEE -> Cancun

  -- Osaka
  CLZ -> Osaka

  -- Amsterdam
  SLOTNUM -> Amsterdam
  DUPN _ -> Amsterdam
  SWAPN _ -> Amsterdam
  EXCHANGE _ _ -> Amsterdam

-- | Whether an opcode is available at a given fork.
availableIn :: Fork -> Opcode' f j -> Bool
availableIn fork = (<= fork) . introducedIn

-- | The static gas cost of an opcode at a given fork.
--
-- Only the fork-dependent static cost is modelled. Dynamic components are
-- excluded: memory expansion, per-word copy and hashing costs, EXP's
-- per-byte cost, LOG topics and data, CALL value transfers and account
-- creation, and SSTORE's storage-dependent cost. From Berlin (EIP-2929),
-- account and slot accesses cost less when warm, which is why 'WarmCold'
-- exists.
data OpcodeGas
  = Fixed !Word
  | WarmCold
      { gasWarm :: !Word
      , gasCold :: !Word
      }
  | Dynamic
  deriving (Eq, Show)

-- | The static gas cost of an opcode at a fork, or 'Nothing' when the fork
-- predates the opcode.
opcodeGas :: Fork -> Opcode' f j -> Maybe OpcodeGas
opcodeGas fork opcode
  | availableIn fork opcode = Just (staticGas fork opcode)
  | otherwise = Nothing

-- | The static gas cost, assuming the opcode exists at the fork.
staticGas :: Fork -> Opcode' f j -> OpcodeGas
staticGas fork opcode = case opcode of
  -- 0s: Stop and Arithmetic Operations
  STOP -> Fixed 0
  ADD -> Fixed 3
  MUL -> Fixed 5
  SUB -> Fixed 3
  DIV -> Fixed 5
  SDIV -> Fixed 5
  MOD -> Fixed 5
  SMOD -> Fixed 5
  ADDMOD -> Fixed 8
  MULMOD -> Fixed 8
  EXP -> Fixed 10 -- plus a per-byte cost (10, then 50 from Spurious)
  SIGNEXTEND -> Fixed 5

  -- 10s: Comparison & Bitwise Logic Operations
  LT -> Fixed 3
  GT -> Fixed 3
  SLT -> Fixed 3
  SGT -> Fixed 3
  EQ -> Fixed 3
  ISZERO -> Fixed 3
  AND -> Fixed 3
  OR -> Fixed 3
  XOR -> Fixed 3
  NOT -> Fixed 3
  BYTE -> Fixed 3
  SHL -> Fixed 3
  SHR -> Fixed 3
  SAR -> Fixed 3
  CLZ -> Fixed 3

  -- 20s: KECCAK256
  KECCAK256 -> Fixed 30 -- plus 6 per word

  -- 30s: Environmental Information
  ADDRESS -> Fixed 2
  BALANCE -> balanceGas fork
  ORIGIN -> Fixed 2
  CALLER -> Fixed 2
  CALLVALUE -> Fixed 2
  CALLDATALOAD -> Fixed 3
  CALLDATASIZE -> Fixed 2
  CALLDATACOPY -> Fixed 3 -- plus 3 per word
  CODESIZE -> Fixed 2
  CODECOPY -> Fixed 3 -- plus 3 per word
  GASPRICE -> Fixed 2
  EXTCODESIZE -> extcodeGas fork
  EXTCODECOPY -> extcodeGas fork -- plus 3 per word
  RETURNDATASIZE -> Fixed 2
  RETURNDATACOPY -> Fixed 3 -- plus 3 per word
  EXTCODEHASH -> extcodehashGas fork

  -- 40s: Block Information
  BLOCKHASH -> Fixed 20
  COINBASE -> Fixed 2
  TIMESTAMP -> Fixed 2
  NUMBER -> Fixed 2
  PREVRANDAO -> Fixed 2
  GASLIMIT -> Fixed 2
  CHAINID -> Fixed 2
  SELFBALANCE -> Fixed 5
  BASEFEE -> Fixed 2
  BLOBHASH -> Fixed 3
  BLOBBASEFEE -> Fixed 2
  SLOTNUM -> Fixed 2

  -- 50s: Stack, Memory, Storage and Flow Operations
  POP -> Fixed 2
  MLOAD -> Fixed 3 -- plus memory expansion
  MSTORE -> Fixed 3 -- plus memory expansion
  MSTORE8 -> Fixed 3 -- plus memory expansion
  SLOAD -> sloadGas fork
  SSTORE -> Dynamic
  JUMP _ -> Fixed 8
  JUMPI _ -> Fixed 10
  PC -> Fixed 2
  MSIZE -> Fixed 2
  GAS -> Fixed 2
  JUMPDEST _ -> Fixed 1
  TLOAD -> Fixed 100
  TSTORE -> Fixed 100
  MCOPY -> Fixed 3 -- plus 3 per word

  -- 5f, 60s & 70s: Push Operations
  PUSH0 -> Fixed 2
  PUSH _ -> Fixed 3

  -- 80s: Duplication Operations (DUP)
  DUP _ -> Fixed 3

  -- 90s: Exchange operations (SWAP)
  SWAP _ -> Fixed 3

  -- a0s: Logging Operations (LOG)
  LOG _ -> Fixed 375 -- plus 375 per topic and 8 per byte

  -- e0s: Extended Stack Operations
  DUPN _ -> Fixed 3
  SWAPN _ -> Fixed 3
  EXCHANGE _ _ -> Fixed 3

  -- f0s: System Operations
  CREATE -> Fixed 32000
  CALL -> callGas fork
  CALLCODE -> callGas fork
  RETURN -> Fixed 0
  DELEGATECALL -> callGas fork
  CREATE2 -> Fixed 32000 -- plus 6 per word
  STATICCALL -> staticcallGas fork
  REVERT -> Fixed 0
  INVALID -> Fixed 0 -- consumes all remaining gas
  SELFDESTRUCT -> selfdestructGas fork

-- | 'BALANCE': 20, then 400 in Tangerine, 700 in Istanbul, and warm/cold
-- from Berlin.
balanceGas :: Fork -> OpcodeGas
balanceGas fork
  | fork < Tangerine = Fixed 20
  | fork < Istanbul = Fixed 400
  | fork < Berlin = Fixed 700
  | otherwise = WarmCold 100 2600

-- | 'EXTCODESIZE' and 'EXTCODECOPY': 20, then 700 in Tangerine, and
-- warm/cold from Berlin.
extcodeGas :: Fork -> OpcodeGas
extcodeGas fork
  | fork < Tangerine = Fixed 20
  | fork < Berlin = Fixed 700
  | otherwise = WarmCold 100 2600

-- | 'EXTCODEHASH': 400 from Constantinople, 700 from Istanbul, and
-- warm/cold from Berlin.
extcodehashGas :: Fork -> OpcodeGas
extcodehashGas fork
  | fork < Istanbul = Fixed 400
  | fork < Berlin = Fixed 700
  | otherwise = WarmCold 100 2600

-- | 'SLOAD': 50, then 200 in Tangerine, 800 in Istanbul, and warm/cold
-- from Berlin.
sloadGas :: Fork -> OpcodeGas
sloadGas fork
  | fork < Tangerine = Fixed 50
  | fork < Istanbul = Fixed 200
  | fork < Berlin = Fixed 800
  | otherwise = WarmCold 100 2100

-- | 'CALL', 'CALLCODE' and 'DELEGATECALL': 40, then 700 in Tangerine, and
-- warm/cold from Berlin.
callGas :: Fork -> OpcodeGas
callGas fork
  | fork < Tangerine = Fixed 40
  | fork < Berlin = Fixed 700
  | otherwise = WarmCold 100 2600

-- | 'STATICCALL': 700 from Byzantium, and warm/cold from Berlin.
staticcallGas :: Fork -> OpcodeGas
staticcallGas fork
  | fork < Berlin = Fixed 700
  | otherwise = WarmCold 100 2600

-- | 'SELFDESTRUCT': free until Tangerine, then 5000.
selfdestructGas :: Fork -> OpcodeGas
selfdestructGas fork
  | fork < Tangerine = Fixed 0
  | otherwise = Fixed 5000

instance Show a => Show (Opcode' f a) where
  show (PUSH n) = "PUSH " <> show n
  show (DUPN n) = "DUPN " <> show n
  show (SWAPN n) = "SWAPN " <> show n
  show (EXCHANGE n m) = "EXCHANGE " <> show n <> " " <> show m
  show (JUMP j) = "JUMP " <> show j
  show (JUMPI j) = "JUMPI " <> show j
  show (JUMPDEST j) = "JUMPDEST " <> show j
  show opcode = Text.unpack (Text.toUpper (opcodeName (opcodeSpec opcode)))

-- | Convert the constant argument of a 'PUSH' to the opcode encoding
-- (0x60--0x7f) and its constant split into 'Word8' segments.
push' :: Word256 -> (Word8, [Word8])
push' i | i < 256 = (0x60, [fromIntegral i])
push' i = (opcode + 1, arg <> [fromIntegral i])
  where
    (opcode, arg) = push' (i `shift` (-8))

-- | The immediate operand of a 'DUPN' or 'SWAPN' instruction encodes the
-- operand @n@ (17--235) as a single byte. 'Word8' arithmetic wraps modulo
-- 256, matching EIP-8024's @encode_single@.
--
-- The encoding is such that the immediate never takes the values
-- 0x5b--0x7f ('validSingle' documents why), and 'encodeSingle' inverts
-- 'decodeSingle' on the operand range 17--235:
--
-- > encodeSingle 17  == 0x80
-- > decodeSingle 0x80 == 17
encodeSingle :: Word8 -> Word8
encodeSingle n = n + 111

-- | Decode the immediate operand of a 'DUPN' or 'SWAPN' instruction into its
-- operand @n@ (17--235), EIP-8024's @decode_single@.
decodeSingle :: Word8 -> Word8
decodeSingle x = x + 145

-- | The immediate operand of an 'EXCHANGE' instruction packs the two
-- operands @n@ and @m@ (with @1 <= n < m@ and @n + m <= 30@) into a single
-- byte, EIP-8024's @encode_pair@.
--
-- > encodePair 2 3   == 0x9d  -- EXCHANGE 2 3
-- > encodePair 1 19  == 0x2f  -- EXCHANGE 1 19
-- > encodePair 14 16 == 0x50  -- EXCHANGE 14 16
encodePair :: Word8 -> Word8 -> Word8
encodePair n m = (16 * q + r) `xor` 143
 where
  (q, r) | m <= 16   = (n - 1, m - 1)
         | otherwise = (29 - m, n - 1)

-- | Decode the immediate operand of an 'EXCHANGE' instruction into its two
-- operands @(n, m)@, EIP-8024's @decode_pair@.
decodePair :: Word8 -> (Word8, Word8)
decodePair x =
  let k = x `xor` 143
      (q, r) = k `divMod` 16
  in if q < r then (q + 1, r + 1) else (r + 1, 29 - q)

-- | Whether a byte is a valid immediate for 'DUPN' and 'SWAPN'. The bytes
-- 0x5b--0x7f are invalid instructions: 0x5b is 'JUMPDEST' and 0x60--0x7f are
-- PUSH1--PUSH32, so masking them from these opcodes' immediates keeps
-- 'JUMPDEST' analysis unchanged (see EIP-8024).
validSingle :: Word8 -> Bool
validSingle x = x <= 90 || x >= 128

-- | Whether a byte is a valid immediate for 'EXCHANGE'. The bytes
-- 0x52--0x7f are invalid instructions, for the same reason as
-- 'validSingle'.
validPair :: Word8 -> Bool
validPair x = x <= 81 || x >= 128

-- | Provide both 'SHA3' and 'KECCAK256' patterns for backwards-compatibility
-- 
-- Note that 'KECCAK256' replaces 'SHA3' because it is more precise.
pattern SHA3 :: forall f j. Opcode' f j
pattern SHA3 = KECCAK256

-- | Use 'DUP1' instead of @'DUP' 'Ord16_1'@.
pattern DUP1 :: forall f j. Opcode' f j
pattern DUP1 = DUP Ord16_1

-- | Use 'DUP2' instead of @'DUP' 'Ord16_2'@.
pattern DUP2 :: forall f j. Opcode' f j
pattern DUP2 = DUP Ord16_2

-- | Use 'DUP3' instead of @'DUP' 'Ord16_3'@.
pattern DUP3 :: forall f j. Opcode' f j
pattern DUP3 = DUP Ord16_3

-- | Use 'DUP4' instead of @'DUP' 'Ord16_4'@.
pattern DUP4 :: forall f j. Opcode' f j
pattern DUP4 = DUP Ord16_4

-- | Use 'DUP5' instead of @'DUP' 'Ord16_5'@.
pattern DUP5 :: forall f j. Opcode' f j
pattern DUP5 = DUP Ord16_5

-- | Use 'DUP6' instead of @'DUP' 'Ord16_6'@.
pattern DUP6 :: forall f j. Opcode' f j
pattern DUP6 = DUP Ord16_6

-- | Use 'DUP7' instead of @'DUP' 'Ord16_7'@.
pattern DUP7 :: forall f j. Opcode' f j
pattern DUP7 = DUP Ord16_7

-- | Use 'DUP8' instead of @'DUP' 'Ord16_8'@.
pattern DUP8 :: forall f j. Opcode' f j
pattern DUP8 = DUP Ord16_8

-- | Use 'DUP9' instead of @'DUP' 'Ord16_9'@.
pattern DUP9 :: forall f j. Opcode' f j
pattern DUP9 = DUP Ord16_9

-- | Use 'DUP10' instead of @'DUP' 'Ord16_10'@.
pattern DUP10 :: forall f j. Opcode' f j
pattern DUP10 = DUP Ord16_10

-- | Use 'DUP11' instead of @'DUP' 'Ord16_11'@.
pattern DUP11 :: forall f j. Opcode' f j
pattern DUP11 = DUP Ord16_11

-- | Use 'DUP12' instead of @'DUP' 'Ord16_12'@.
pattern DUP12 :: forall f j. Opcode' f j
pattern DUP12 = DUP Ord16_12

-- | Use 'DUP13' instead of @'DUP' 'Ord16_13'@.
pattern DUP13 :: forall f j. Opcode' f j
pattern DUP13 = DUP Ord16_13

-- | Use 'DUP14' instead of @'DUP' 'Ord16_14'@.
pattern DUP14 :: forall f j. Opcode' f j
pattern DUP14 = DUP Ord16_14

-- | Use 'DUP15' instead of @'DUP' 'Ord16_15'@.
pattern DUP15 :: forall f j. Opcode' f j
pattern DUP15 = DUP Ord16_15

-- | Use 'DUP16' instead of @'DUP' 'Ord16_16'@.
pattern DUP16 :: forall f j. Opcode' f j
pattern DUP16 = DUP Ord16_16

-- | Use 'SWAP1' instead of @'SWAP' 'Ord16_1'@, etc.
pattern SWAP1 :: forall f j. Opcode' f j
pattern SWAP1 = SWAP Ord16_1

-- | Use 'SWAP2' instead of @'SWAP' 'Ord16_2'@, etc.
pattern SWAP2 :: forall f j. Opcode' f j
pattern SWAP2 = SWAP Ord16_2

-- | Use 'SWAP3' instead of @'SWAP' 'Ord16_3'@, etc.
pattern SWAP3 :: forall f j. Opcode' f j
pattern SWAP3 = SWAP Ord16_3

-- | Use 'SWAP4' instead of @'SWAP' 'Ord16_4'@, etc.
pattern SWAP4 :: forall f j. Opcode' f j
pattern SWAP4 = SWAP Ord16_4

-- | Use 'SWAP5' instead of @'SWAP' 'Ord16_5'@, etc.
pattern SWAP5 :: forall f j. Opcode' f j
pattern SWAP5 = SWAP Ord16_5

-- | Use 'SWAP6' instead of @'SWAP' 'Ord16_6'@, etc.
pattern SWAP6 :: forall f j. Opcode' f j
pattern SWAP6 = SWAP Ord16_6

-- | Use 'SWAP7' instead of @'SWAP' 'Ord16_7'@, etc.
pattern SWAP7 :: forall f j. Opcode' f j
pattern SWAP7 = SWAP Ord16_7

-- | Use 'SWAP8' instead of @'SWAP' 'Ord16_8'@, etc.
pattern SWAP8 :: forall f j. Opcode' f j
pattern SWAP8 = SWAP Ord16_8

-- | Use 'SWAP9' instead of @'SWAP' 'Ord16_9'@, etc.
pattern SWAP9 :: forall f j. Opcode' f j
pattern SWAP9 = SWAP Ord16_9

-- | Use 'SWAP10' instead of @'SWAP' 'Ord16_10'@, etc.
pattern SWAP10 :: forall f j. Opcode' f j
pattern SWAP10 = SWAP Ord16_10

-- | Use 'SWAP11' instead of @'SWAP' 'Ord16_11'@, etc.
pattern SWAP11 :: forall f j. Opcode' f j
pattern SWAP11 = SWAP Ord16_11

-- | Use 'SWAP12' instead of @'SWAP' 'Ord16_12'@, etc.
pattern SWAP12 :: forall f j. Opcode' f j
pattern SWAP12 = SWAP Ord16_12

-- | Use 'SWAP13' instead of @'SWAP' 'Ord16_13'@, etc.
pattern SWAP13 :: forall f j. Opcode' f j
pattern SWAP13 = SWAP Ord16_13

-- | Use 'SWAP14' instead of @'SWAP' 'Ord16_14'@, etc.
pattern SWAP14 :: forall f j. Opcode' f j
pattern SWAP14 = SWAP Ord16_14

-- | Use 'SWAP15' instead of @'SWAP' 'Ord16_15'@, etc.
pattern SWAP15 :: forall f j. Opcode' f j
pattern SWAP15 = SWAP Ord16_15

-- | Use 'SWAP16' instead of @'SWAP' 'Ord16_16'@, etc.
pattern SWAP16 :: forall f j. Opcode' f j
pattern SWAP16 = SWAP Ord16_16

-- | Use 'LOG0' instead of @'LOG' 'Ord5_0'@.
pattern LOG0 :: forall f j. Opcode' f j
pattern LOG0 = LOG Ord5_0

-- | Use 'LOG1' instead of @'LOG' 'Ord5_1'@.
pattern LOG1 :: forall f j. Opcode' f j
pattern LOG1 = LOG Ord5_1

-- | Use 'LOG2' instead of @'LOG' 'Ord5_2'@.
pattern LOG2 :: forall f j. Opcode' f j
pattern LOG2 = LOG Ord5_2

-- | Use 'LOG3' instead of @'LOG' 'Ord5_3'@.
pattern LOG3 :: forall f j. Opcode' f j
pattern LOG3 = LOG Ord5_3

-- | Use 'LOG4' instead of @'LOG' 'Ord5_4'@.
pattern LOG4 :: forall f j. Opcode' f j
pattern LOG4 = LOG Ord5_4

-- | Use 'PREVRANDAO' instead of @'DIFFICULTY'@: the opcode was renamed in
-- Paris (EIP-4399), but both names are available in every fork.
pattern DIFFICULTY :: forall f j. Opcode' f j
pattern DIFFICULTY = PREVRANDAO

-- | Use 'SELFDESTRUCT' instead of @'SUICIDE'@: the opcode was renamed in
-- 2016 (EIP-6), but both names are available in every fork.
pattern SUICIDE :: forall f j. Opcode' f j
pattern SUICIDE = SELFDESTRUCT
