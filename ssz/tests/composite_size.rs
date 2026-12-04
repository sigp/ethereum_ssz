//! SSZ refuses a container, list or vector encoding of `2^32` bytes or more.

#[cfg(target_pointer_width = "64")]
#[test]
fn the_bound_is_2_pow_32_bytes() {
    use ssz::{DecodeError, MAX_LENGTH_VALUE};

    assert_eq!(ssz::check_composite_size(MAX_LENGTH_VALUE), Ok(()));
    assert_eq!(
        ssz::check_composite_size(MAX_LENGTH_VALUE + 1),
        Err(DecodeError::InvalidByteLength {
            len: MAX_LENGTH_VALUE + 1,
            expected: MAX_LENGTH_VALUE
        })
    );
}

/// Decoders on inputs of `2^32 - 1` bytes or more, which only 64-bit targets can hold. On Unix the
/// zeroed input is mapped lazily, so these tests touch almost no memory; they live in their own test
/// binary because a host that cannot reserve 4 GiB aborts it.
#[cfg(all(target_pointer_width = "64", unix, not(miri)))]
mod large_inputs {
    use alloy_primitives::{Address, Bloom, Bytes, FixedBytes};
    use smallvec::SmallVec;
    use ssz::MAX_LENGTH_VALUE;
    use ssz::{Decode, DecodeError};
    use ssz_derive::Decode;
    use std::collections::{BTreeMap, BTreeSet};

    /// A fixed-size item of `N` bytes that decodes without reading them.
    #[derive(Debug, PartialEq, Eq, PartialOrd, Ord)]
    struct Blank<const N: usize>;

    impl<const N: usize> Decode for Blank<N> {
        fn is_ssz_fixed_len() -> bool {
            true
        }

        fn ssz_fixed_len() -> usize {
            N
        }

        fn from_ssz_bytes(_bytes: &[u8]) -> Result<Self, DecodeError> {
            Ok(Self)
        }
    }

    /// Two of these fill `2^32` bytes, the shortest length SSZ refuses.
    type Half = Blank<{ 1 << 31 }>;
    type Quarter = Blank<{ 1 << 30 }>;

    /// A variable-size item that decodes without reading its bytes.
    #[derive(Debug)]
    struct Ignored;

    impl Decode for Ignored {
        fn is_ssz_fixed_len() -> bool {
            false
        }

        fn from_ssz_bytes(_bytes: &[u8]) -> Result<Self, DecodeError> {
            Ok(Self)
        }
    }

    #[derive(Debug, Decode)]
    struct Fixed {
        _a: Half,
        _b: Half,
    }

    /// One byte short of `Fixed`, so exactly `MAX_LENGTH_VALUE` bytes.
    #[derive(Debug, Decode)]
    struct LongestFixed {
        _a: Half,
        _b: Blank<{ (1 << 31) - 1 }>,
    }

    #[derive(Debug, Decode)]
    struct Variable {
        _a: u8,
        _b: Ignored,
    }

    /// `len` bytes that start with `prefix` and are zero after it.
    fn input(len: usize, prefix: &[u8]) -> Vec<u8> {
        let mut bytes = vec![0u8; len];
        bytes[..prefix.len()].copy_from_slice(prefix);
        bytes
    }

    fn refused<T: Decode + std::fmt::Debug>(prefix: &[u8]) {
        let bytes = input(MAX_LENGTH_VALUE + 1, prefix);
        assert_eq!(
            T::from_ssz_bytes(&bytes).unwrap_err(),
            DecodeError::InvalidByteLength {
                len: bytes.len(),
                expected: MAX_LENGTH_VALUE
            },
            "{}",
            std::any::type_name::<T>()
        );
    }

    fn accepted<T: Decode + std::fmt::Debug>(prefix: &[u8]) {
        let bytes = input(MAX_LENGTH_VALUE, prefix);
        assert!(
            T::from_ssz_bytes(&bytes).is_ok(),
            "{}",
            std::any::type_name::<T>()
        );
    }

    #[test]
    fn decoders_refuse_encodings_of_2_pow_32_bytes() {
        // Each input is well formed except for its length. The tuple and the derived
        // variable-size container hold one `u8`, then one offset of 5.
        refused::<Fixed>(&[]);
        refused::<(u8, Ignored)>(&[0, 5, 0, 0, 0]);
        refused::<Variable>(&[0, 5, 0, 0, 0]);
        refused::<Vec<Half>>(&[]);
        refused::<SmallVec<[Half; 2]>>(&[]);
        refused::<BTreeSet<Half>>(&[]);
        refused::<BTreeMap<Quarter, Quarter>>(&[]);
        refused::<[u8; 32]>(&[]);
        refused::<FixedBytes<32>>(&[]);
        refused::<Address>(&[]);
        refused::<Bloom>(&[]);
        refused::<Bytes>(&[]);
    }

    #[test]
    fn decoders_accept_encodings_of_2_pow_32_minus_1_bytes() {
        accepted::<LongestFixed>(&[]);
        accepted::<(u8, Ignored)>(&[0, 5, 0, 0, 0]);
    }

    #[test]
    fn variable_length_list_helper_refuses_encodings_of_2_pow_32_bytes() {
        // One offset of 4, so one item holding all the remaining bytes.
        let bytes = input(MAX_LENGTH_VALUE + 1, &[4, 0, 0, 0]);
        let result: Result<Vec<Ignored>, _> =
            ssz::decode_list_of_variable_length_items(&bytes, None);
        assert_eq!(
            result.unwrap_err(),
            DecodeError::InvalidByteLength {
                len: bytes.len(),
                expected: MAX_LENGTH_VALUE
            }
        );
    }
}
