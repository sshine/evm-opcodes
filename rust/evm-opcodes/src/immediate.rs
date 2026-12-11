//! Immediate-operand encoding for the EIP-8024 extended stack operations.
//!
//! `DUPN` (0xe6), `SWAPN` (0xe7) and `EXCHANGE` (0xe8) each carry a 1-byte
//! immediate operand. The valid immediates exclude the bytes 0x5b - 0x7f (for
//! `DUPN`/`SWAPN`) and 0x52 - 0x7f (for `EXCHANGE`): 0x5b is `JUMPDEST` and
//! 0x60 - 0x7f are `PUSH1` - `PUSH32`, so excluding them from the immediates
//! keeps `JUMPDEST` analysis unchanged by the introduction of these opcodes.
//!
//! These functions mirror EIP-8024's reference `encode_single`, `decode_single`,
//! `encode_pair` and `decode_pair`:
//! <https://eips.ethereum.org/EIPS/eip-8024>

/// Encode the immediate operand of a `DUPN` or `SWAPN` instruction. The
/// operand `n` ranges 17 - 235.
///
/// ```text
/// encode_single(17)  == 0x80   // e680 is [DUPN 17]
/// ```
pub(crate) fn encode_single(n: u8) -> u8 {
    n.wrapping_add(111)
}

/// Decode the immediate operand of a `DUPN` or `SWAPN` instruction into its
/// operand `n` (17 - 235).
///
/// ```text
/// decode_single(0xdb) == 108    // e7db is [SWAPN 108]
/// ```
pub(crate) fn decode_single(x: u8) -> u8 {
    x.wrapping_add(145)
}

/// Whether a byte is a valid immediate for `DUPN` and `SWAPN`: the bytes
/// 0x5b - 0x7f are invalid instructions.
pub(crate) fn valid_single(x: u8) -> bool {
    x <= 90 || x >= 128
}

/// Encode the two operands of an `EXCHANGE` instruction into its immediate
/// operand, with `1 <= n < m` and `n + m <= 30`.
///
/// ```text
/// encode_pair(2, 3)   == 0x9d   // e89d is [EXCHANGE 2 3]
/// encode_pair(1, 19)  == 0x2f   // e82f is [EXCHANGE 1 19]
/// encode_pair(14, 16) == 0x50   // e850 is [EXCHANGE 14 16]
/// ```
pub(crate) fn encode_pair(n: u8, m: u8) -> u8 {
    let (q, r) = if m <= 16 {
        (n.wrapping_sub(1), m.wrapping_sub(1))
    } else {
        (29u8.wrapping_sub(m), n.wrapping_sub(1))
    };
    let k = 16 * u16::from(q) + u16::from(r);
    u8::try_from(k ^ 143).expect("EXCHANGE operands must satisfy 1 <= n < m and n + m <= 30")
}

/// Decode the immediate operand of an `EXCHANGE` instruction into its two
/// operands `(n, m)`, with `1 <= n < m` and `n + m <= 30`.
pub(crate) fn decode_pair(x: u8) -> (u8, u8) {
    let k = u16::from(x ^ 143);
    let (q, r) = (k / 16, k % 16);
    if q < r {
        ((q + 1) as u8, (r + 1) as u8)
    } else {
        ((r + 1) as u8, (29 - q) as u8)
    }
}

/// Whether a byte is a valid immediate for `EXCHANGE`: the bytes
/// 0x52 - 0x7f are invalid instructions.
pub(crate) fn valid_pair(x: u8) -> bool {
    x <= 81 || x >= 128
}

#[cfg(test)]
mod tests {
    use super::*;

    /// `encode_single` and `decode_single` are inverses on the operand range
    /// 17 - 235, and the valid immediates exclude 0x5b - 0x7f.
    #[test]
    fn single_roundtrip() {
        for n in 17..=235u8 {
            let x = encode_single(n);
            assert!(valid_single(x), "immediate {x:#04x} must be valid");
            assert_eq!(decode_single(x), n);
        }
    }

    /// `encode_pair` and `decode_pair` are inverses on the operand pairs
    /// `1 <= n < m` with `n + m <= 30`, and the valid immediates exclude
    /// 0x52 - 0x7f.
    #[test]
    fn pair_roundtrip() {
        for n in 1..=14u8 {
            for m in (n + 1)..=(30 - n) {
                let x = encode_pair(n, m);
                assert!(valid_pair(x), "immediate {x:#04x} must be valid");
                assert_eq!(decode_pair(x), (n, m));
            }
        }
    }

    /// The assembly/disassembly test vectors from EIP-8024's "Test Cases".
    #[test]
    fn eip8024_vectors() {
        assert_eq!(encode_single(17), 0x80);
        assert_eq!(decode_single(0xdb), 108);
        assert_eq!(encode_pair(2, 3), 0x9d);
        assert_eq!(decode_pair(0x9d), (2, 3));
        assert_eq!(decode_pair(0x2f), (1, 19));
        assert_eq!(decode_pair(0x50), (14, 16));
        assert_eq!(decode_pair(0x51), (14, 15));
        assert!(!valid_single(0x5b) && !valid_pair(0x52));
    }
}
