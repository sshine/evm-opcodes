use std::collections::BTreeSet;

use evm_opcodes::{
    Opcode, Ord5, Ord16, PlainOpcode, U256, jump, jumpdest, jumpi, pack, read_op, to_bytes, to_hex,
};
use proptest::prelude::*;

/// Every single-byte opcode (i.e. everything except `PUSH` with a constant).
fn single_byte_opcodes() -> Vec<PlainOpcode> {
    use Opcode::*;
    let mut ops = vec![
        Stop,
        Add,
        Mul,
        Sub,
        Div,
        Sdiv,
        Mod,
        Smod,
        Addmod,
        Mulmod,
        Exp,
        Signextend,
        Lt,
        Gt,
        Slt,
        Sgt,
        Eq,
        Iszero,
        And,
        Or,
        Xor,
        Not,
        Byte,
        Shl,
        Shr,
        Sar,
        Clz,
        Keccak256,
        Address,
        Balance,
        Origin,
        Caller,
        Callvalue,
        Calldataload,
        Calldatasize,
        Calldatacopy,
        Codesize,
        Codecopy,
        Gasprice,
        Extcodesize,
        Extcodecopy,
        Returndatasize,
        Returndatacopy,
        Extcodehash,
        Blockhash,
        Coinbase,
        Timestamp,
        Number,
        Prevrandao,
        Gaslimit,
        Chainid,
        Selfbalance,
        Basefee,
        Blobhash,
        Blobbasefee,
        Slotnum,
        Pop,
        Mload,
        Mstore,
        Mstore8,
        Sload,
        Sstore,
        Pc,
        Msize,
        Gas,
        Tload,
        Tstore,
        Mcopy,
        Push0,
        Create,
        Call,
        Callcode,
        Return,
        Delegatecall,
        Create2,
        Staticcall,
        Revert,
        Invalid,
        Selfdestruct,
    ];
    ops.push(jump());
    ops.push(jumpi());
    ops.push(jumpdest());
    for n in 1..=16 {
        ops.push(Dup(Ord16::from_num(n).unwrap()));
        ops.push(Swap(Ord16::from_num(n).unwrap()));
    }
    for n in 0..=4 {
        ops.push(Log(Ord5::from_num(n).unwrap()));
    }
    ops
}

/// The EIP-8024 extended stack opcodes, one sample per opcode covering the
/// `encode_pair` branches and the operand extremes.
fn extended_stack_opcodes() -> Vec<PlainOpcode> {
    vec![
        Opcode::Dupn(17),
        Opcode::Dupn(145),
        Opcode::Dupn(235),
        Opcode::Swapn(17),
        Opcode::Swapn(108),
        Opcode::Swapn(235),
        Opcode::Exchange(1, 2),
        Opcode::Exchange(2, 3),
        Opcode::Exchange(1, 19),
        Opcode::Exchange(14, 15),
        Opcode::Exchange(14, 16),
    ]
}

#[test]
fn single_byte_roundtrip() {
    for op in single_byte_opcodes() {
        let bytes = pack(std::slice::from_ref(&op));
        let (head, tail) = bytes.split_first().expect("non-empty encoding");
        assert_eq!(read_op(*head, tail), Some(op.clone()), "roundtrip for {op}");
    }
}

#[test]
fn extended_stack_roundtrip() {
    for op in extended_stack_opcodes() {
        let bytes = pack(std::slice::from_ref(&op));
        let (head, tail) = bytes.split_first().expect("non-empty encoding");
        assert_eq!(read_op(*head, tail), Some(op.clone()), "roundtrip for {op}");
        assert_eq!(bytes.len(), 2, "two-byte encoding for {op}");
    }
}

#[test]
fn read_op_coverage() {
    // The set of leading bytes that must decode, plus the whole PUSH range
    // and the EIP-8024 extended stack opcodes.
    let mut defined: BTreeSet<u8> = single_byte_opcodes()
        .iter()
        .map(|op| to_bytes(op)[0])
        .collect();
    defined.extend(0x60..=0x7f);
    defined.extend(extended_stack_opcodes().iter().map(|op| to_bytes(op)[0]));

    let filler = [0u8; 32];
    for b in 0u8..=255 {
        let got = read_op(b, &filler);
        if defined.contains(&b) {
            assert!(got.is_some(), "expected {b:#04x} to decode");
        } else {
            assert!(got.is_none(), "expected {b:#04x} to be undefined");
        }
    }
}

#[test]
fn display_names() {
    assert_eq!(Opcode::<()>::Add.to_string(), "ADD");
    assert_eq!(Opcode::<()>::Clz.to_string(), "CLZ");
    assert_eq!(Opcode::<()>::Keccak256.to_string(), "KECCAK256");
    assert_eq!(Opcode::<()>::Selfdestruct.to_string(), "SELFDESTRUCT");
    assert_eq!(Opcode::<()>::Slotnum.to_string(), "SLOTNUM");
    assert_eq!(Opcode::<()>::Dup(Ord16::N1).to_string(), "DUP1");
    assert_eq!(Opcode::<()>::Swap(Ord16::N16).to_string(), "SWAP16");
    assert_eq!(Opcode::<()>::Log(Ord5::N0).to_string(), "LOG0");
    assert_eq!(Opcode::<()>::Push(U256::from(255)).to_string(), "PUSH 255");
    assert_eq!(Opcode::<()>::Dupn(17).to_string(), "DUPN 17");
    assert_eq!(Opcode::<()>::Swapn(108).to_string(), "SWAPN 108");
    assert_eq!(Opcode::<()>::Exchange(2, 3).to_string(), "EXCHANGE 2 3");
    assert_eq!(Opcode::Jump("loop").to_string(), "JUMP loop");
}

/// Assembly and disassembly test vectors for the extended stack operations,
/// from EIP-8024's "Test Cases" section.
#[test]
fn eip8024_assembly_disassembly() {
    assert_eq!(to_hex(&[Opcode::Dupn(17)]), "e680");
    assert_eq!(to_hex(&[Opcode::Swapn(108)]), "e7db");
    assert_eq!(to_hex(&[Opcode::Dupn(17), jumpdest()]), "e6805b");
    assert_eq!(to_hex(&[Opcode::Exchange(2, 3)]), "e89d");
    assert_eq!(to_hex(&[Opcode::Exchange(1, 19)]), "e82f");
    assert_eq!(to_hex(&[Opcode::Exchange(14, 16)]), "e850");
    assert_eq!(to_hex(&[Opcode::Exchange(14, 15)]), "e851");

    // Immediates in the disallowed ranges are invalid instructions, so
    // disassemblers decode them as INVALID and do not consume the next byte.
    assert_eq!(read_op(0xe7, &[0x5b]), None); // e75b is [INVALID_SWAPN, JUMPDEST]
    assert_eq!(read_op(0xe6, &[0x5f]), None); // e65f is [INVALID_DUPN, PUSH0]
    assert_eq!(read_op(0xe8, &[0x52]), None); // e852 is [INVALID_EXCHANGE, MSTORE]
    assert_eq!(read_op(0xe6, &[0x60]), None); // e6605b is [INVALID_DUPN, PUSH1 0x5b]
    assert_eq!(read_op(0x60, &[0x5b]), Some(Opcode::Push(U256::from(0x5b))));

    // An absent immediate reads as 0, matching the EVM's rule that code
    // beyond its end reads as 0.
    assert_eq!(read_op(0xe6, &[]), Some(Opcode::Dupn(145)));
}

/// Cross-language parity: this program's hex is produced by the Haskell
/// `evm-opcodes` `toHex` on the identical opcode list.
#[test]
fn hex_parity_with_haskell() {
    use Opcode::*;
    let program: Vec<PlainOpcode> = vec![
        Push0,
        Push(U256::from(255)),
        Push(U256::from(256)),
        Push(U256::from(66051)),
        Dup(Ord16::N1),
        Swap(Ord16::N16),
        Log(Ord5::N0),
        Clz,
        jump(),
        jumpi(),
        jumpdest(),
        Mcopy,
        Push(U256::from(0)),
        Stop,
        Slotnum,
        Dupn(17),
        Swapn(108),
        Exchange(2, 3),
    ];
    assert_eq!(
        to_hex(&program),
        "5f60ff61010062010203809fa01e56575b5e6000004be680e7dbe89d"
    );
}

proptest! {
    #[test]
    fn push_roundtrip(bytes in any::<[u8; 32]>()) {
        let n = U256::from_be_bytes::<32>(bytes);
        let op: PlainOpcode = Opcode::Push(n);
        let encoded = pack(std::slice::from_ref(&op));
        let (head, tail) = encoded.split_first().unwrap();
        prop_assert_eq!(read_op(*head, tail), Some(op));
    }

    /// DUPN and SWAPN roundtrip over their whole operand range 17 - 235.
    #[test]
    fn dupn_swapn_roundtrip(n in 17u8..=235) {
        for op in [Opcode::Dupn(n), Opcode::Swapn(n)] {
            let encoded = pack(std::slice::from_ref(&op));
            let (head, tail) = encoded.split_first().unwrap();
            prop_assert_eq!(read_op(*head, tail), Some(op));
            prop_assert_eq!(encoded.len(), 2);
        }
    }

    /// EXCHANGE roundtrips over the whole valid operand space
    /// 1 <= n < m, n + m <= 30.
    #[test]
    fn exchange_roundtrip((n, m) in exchange_operands()) {
        let op: PlainOpcode = Opcode::Exchange(n, m);
        let encoded = pack(std::slice::from_ref(&op));
        let (head, tail) = encoded.split_first().unwrap();
        prop_assert_eq!(read_op(*head, tail), Some(op));
        prop_assert_eq!(encoded.len(), 2);
    }
}

/// EXCHANGE operates on the (n+1)'th and (m+1)'th stack items, with
/// 1 <= n < m and n + m <= 30.
fn exchange_operands() -> impl Strategy<Value = (u8, u8)> {
    (1u8..=14).prop_flat_map(|n| (Just(n), (n + 1)..=(30 - n)))
}
