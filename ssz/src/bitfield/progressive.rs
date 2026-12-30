//! Provides `Bitfield<Progressive<N>>` (ProgressiveBitList)
//! for encoding and decoding bitlists with an optional length limit.
use crate::{
    bitfield::{
        bytes_for_bit_len, variable_bitfield_ssz_append, variable_bitfield_ssz_bytes_len, Bitfield,
        BitfieldBehaviour, Error, SMALLVEC_LEN,
    },
    Decode, DecodeError, Encode,
};
use core::marker::PhantomData;
use serde::de::{Deserialize, Deserializer};
use serde::ser::{Serialize, Serializer};
use serde_utils::hex::{encode as hex_encode, PrefixedHexVisitor};
use smallvec::{smallvec, SmallVec, ToSmallVec};
use typenum::Unsigned;

/// Expands to the [`typenum`] number with the given binary digits, most significant first.
/// For example, `uint!(1 0 1)` is `U5`.
///
/// These literals compile much faster than numbers built with type-level arithmetic.
macro_rules! uint {
    // Wrap the number so far in one `UInt<_, B0>` or `UInt<_, B1>` per digit.
    (@wrap $acc:ty;) => { $acc };
    (@wrap $acc:ty; 0 $($rest:tt)*) => {
        uint!(@wrap typenum::UInt<$acc, typenum::B0>; $($rest)*)
    };
    (@wrap $acc:ty; 1 $($rest:tt)*) => {
        uint!(@wrap typenum::UInt<$acc, typenum::B1>; $($rest)*)
    };
    // The first digit must be 1, because typenum numbers have no leading zeros.
    (1 $($rest:tt)*) => { uint!(@wrap typenum::UInt<typenum::UTerm, typenum::B1>; $($rest)*) };
}

/// `u64::MAX` as a [`typenum`] number. A [`ProgressiveBitList`] with this limit has no length
/// limit.
pub type NoLimit = uint!(
    1 1 1 1 1 1 1 1  1 1 1 1 1 1 1 1  1 1 1 1 1 1 1 1  1 1 1 1 1 1 1 1
    1 1 1 1 1 1 1 1  1 1 1 1 1 1 1 1  1 1 1 1 1 1 1 1  1 1 1 1 1 1 1 1
);

const _: () = assert!(NoLimit::U64 == u64::MAX);

/// A marker struct used to declare progressive behaviour on a Bitfield, with an optional length
/// limit `N`.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct Progressive<N = NoLimit> {
    _phantom: PhantomData<N>,
}

impl<N: Unsigned + Clone> BitfieldBehaviour for Progressive<N> {}

/// A heap-allocated, ordered, variable-length collection of `bool` values (EIP-7916).
///
/// `N` is a [`typenum`] number. The default, [`NoLimit`], allows any length. Any other value is a
/// limit, checked whenever a bitlist is created or decoded. The limit does not change the SSZ
/// encoding or the hash tree root, so you can add or change it on a field without a consensus
/// change.
pub type ProgressiveBitList<N = NoLimit> = Bitfield<Progressive<N>>;

impl<N: Unsigned + Clone> Bitfield<Progressive<N>> {
    /// Instantiate with capacity for `num_bits` boolean values. The length cannot be grown or
    /// shrunk after instantiation.
    ///
    /// All bits are initialized to `false`.
    ///
    /// Returns `Err` if `num_bits` exceeds the limit `N`.
    pub fn with_capacity(num_bits: usize) -> Result<Self, Error> {
        Self::check_len(num_bits)?;
        Ok(Self::zeroed(num_bits))
    }

    /// Returns the length limit, or `None` if there is no limit (`N = NoLimit`).
    pub fn max_len() -> Option<usize> {
        if N::to_u64() == u64::MAX {
            None
        } else {
            // A limit that does not fit in `usize` cannot be reached.
            Some(usize::try_from(N::to_u64()).unwrap_or(usize::MAX))
        }
    }

    /// Returns `Err` if a bitlist of `len` bits would exceed the limit `N`.
    fn check_len(len: usize) -> Result<(), Error> {
        match Self::max_len() {
            Some(max_len) if len > max_len => Err(Error::OutOfBounds {
                i: len,
                len: max_len,
            }),
            _ => Ok(()),
        }
    }

    /// Returns a new bitlist with the same length as `self`, with all bits set to `false`.
    ///
    /// Compared to `with_capacity`, this is infallible.
    pub fn clone_zeroed(&self) -> Self {
        // As long as `self`, so within the limit.
        Self::zeroed(self.len())
    }

    /// A bitlist of `num_bits` `false` bits, without checking the limit.
    fn zeroed(num_bits: usize) -> Self {
        Self {
            bytes: smallvec![0; bytes_for_bit_len(num_bits)],
            len: num_bits,
            _phantom: PhantomData,
        }
    }

    /// Consumes `self`, returning a serialized representation.
    ///
    /// The output is faithful to the SSZ encoding of `self`, such that a leading `true` bit is
    /// used to indicate the length of the bitfield.
    ///
    /// ## Example
    /// ```
    /// use ssz::ProgressiveBitList;
    /// use smallvec::SmallVec;
    /// use typenum;
    ///
    /// let b = ProgressiveBitList::<typenum::U8>::with_capacity(4).unwrap();
    ///
    /// assert_eq!(b.into_bytes(), SmallVec::from_buf([0b0001_0000]));
    /// ```
    pub fn into_bytes(self) -> SmallVec<[u8; SMALLVEC_LEN]> {
        let len = self.len();
        let mut bytes = self.bytes;

        bytes.resize(bytes_for_bit_len(len + 1), 0);

        let mut bitfield: Bitfield<Progressive<N>> = Bitfield::from_raw_bytes(bytes, len + 1)
            .unwrap_or_else(|_| {
                unreachable!(
                    "Bitfield with {} bytes must have enough capacity for {} bits.",
                    bytes_for_bit_len(len + 1),
                    len + 1
                )
            });
        bitfield
            .set(len, true)
            .expect("len must be in bounds for bitfield.");

        bitfield.bytes
    }

    /// Instantiates a new instance from `bytes`. Consumes the same format that `self.into_bytes()`
    /// produces (SSZ).
    ///
    /// Returns `Err` if `bytes` are not a valid encoding, or encode more than `N` bits.
    pub fn from_bytes(bytes: SmallVec<[u8; SMALLVEC_LEN]>) -> Result<Self, Error> {
        let bytes_len = bytes.len();
        let mut initial_bitfield: Bitfield<Progressive<N>> = {
            let num_bits = bytes.len() * 8;
            Bitfield::from_raw_bytes(bytes, num_bits)?
        };

        let len = initial_bitfield
            .highest_set_bit()
            .ok_or(Error::MissingLengthInformation)?;

        // The length bit should be in the last byte, or else it means we have too many bytes.
        if len / 8 + 1 != bytes_len {
            return Err(Error::InvalidByteCount {
                given: bytes_len,
                expected: len / 8 + 1,
            });
        }
        Self::check_len(len)?;

        initial_bitfield
            .set(len, false)
            .expect("Bit has been confirmed to exist");

        let mut bytes = initial_bitfield.into_raw_bytes();

        bytes.truncate(bytes_for_bit_len(len));

        Self::from_raw_bytes(bytes, len)
    }

    /// Compute the intersection of two ProgressiveBitLists of potentially different lengths.
    ///
    /// Return a new ProgressiveBitList with length equal to the shorter of the two inputs.
    pub fn intersection(&self, other: &Self) -> Self {
        let min_len = std::cmp::min(self.len(), other.len());
        // Not longer than `self`, so within the limit.
        let mut result = Self::zeroed(min_len);
        // Bitwise-and the bytes together, starting from the left of each vector. This takes care
        // of masking out any entries beyond `min_len` as well, assuming the bitfield doesn't
        // contain any set bits beyond its length.
        for i in 0..result.bytes.len() {
            result.bytes[i] = self.bytes[i] & other.bytes[i];
        }
        result
    }

    /// Compute the union of two ProgressiveBitLists of potentially different lengths.
    ///
    /// Return a new ProgressiveBitList with length equal to the longer of the two inputs.
    pub fn union(&self, other: &Self) -> Self {
        let max_len = std::cmp::max(self.len(), other.len());
        // As long as `self` or `other`, so within the limit.
        let mut result = Self::zeroed(max_len);
        for i in 0..result.bytes.len() {
            result.bytes[i] =
                self.bytes.get(i).copied().unwrap_or(0) | other.bytes.get(i).copied().unwrap_or(0);
        }
        result
    }
}

impl<N: Unsigned + Clone> Encode for Bitfield<Progressive<N>> {
    fn is_ssz_fixed_len() -> bool {
        false
    }

    fn ssz_bytes_len(&self) -> usize {
        variable_bitfield_ssz_bytes_len(self.len())
    }

    fn ssz_append(&self, buf: &mut Vec<u8>) {
        variable_bitfield_ssz_append(&self.bytes, self.len(), buf)
    }
}

impl<N: Unsigned + Clone> Decode for Bitfield<Progressive<N>> {
    fn is_ssz_fixed_len() -> bool {
        false
    }

    fn from_ssz_bytes(bytes: &[u8]) -> Result<Self, DecodeError> {
        Self::from_bytes(bytes.to_smallvec()).map_err(|e| {
            DecodeError::BytesInvalid(format!("ProgressiveBitList failed to decode: {:?}", e))
        })
    }
}

impl<N: Unsigned + Clone> Serialize for Bitfield<Progressive<N>> {
    /// Serde serialization is compliant with the Ethereum YAML test format.
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: Serializer,
    {
        serializer.serialize_str(&hex_encode(self.as_ssz_bytes()))
    }
}

impl<'de, N: Unsigned + Clone> Deserialize<'de> for Bitfield<Progressive<N>> {
    /// Serde serialization is compliant with the Ethereum YAML test format.
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        let bytes = deserializer.deserialize_str(PrefixedHexVisitor)?;
        Self::from_ssz_bytes(&bytes)
            .map_err(|e| serde::de::Error::custom(format!("ProgressiveBitList {:?}", e)))
    }
}

#[cfg(feature = "arbitrary")]
impl<N: Unsigned + Clone> arbitrary::Arbitrary<'_> for Bitfield<Progressive<N>> {
    fn arbitrary(u: &mut arbitrary::Unstructured<'_>) -> arbitrary::Result<Self> {
        // Pick a reasonable maximum bit length for testing, within the limit.
        const MAX_BITS: usize = 512 * 8;
        let max_bits = Self::max_len().map_or(MAX_BITS, |max_len| max_len.min(MAX_BITS));

        let len = u.int_in_range(0..=max_bits)?;
        // The encoding requires len data bits + 1 length bit.
        let num_bytes = bytes_for_bit_len(len + 1);
        let mut vec = smallvec![0u8; num_bytes];
        u.fill_buffer(&mut vec)?;
        // Place the length bit at position `len` and clear everything above it
        // in the last byte. Bits below the length bit are random data.
        let length_bit_byte = len / 8;
        let length_bit_pos = len % 8;
        vec[length_bit_byte] &= crate::bitfield::last_byte_mask(len);
        vec[length_bit_byte] |= 1u8 << length_bit_pos;
        Self::from_bytes(vec).map_err(|_| arbitrary::Error::IncorrectFormat)
    }
}

#[cfg(test)]
mod progressive_bitlist {
    use super::*;
    use typenum::{U0, U8};

    /// The unlimited bitlist, so test calls need no type annotations.
    type ProgressiveBitList = crate::ProgressiveBitList;
    type ProgressiveBitList8 = crate::ProgressiveBitList<U8>;

    #[test]
    fn ssz_encode() {
        assert_eq!(
            ProgressiveBitList::with_capacity(0).unwrap().as_ssz_bytes(),
            vec![0b0000_0001],
        );

        assert_eq!(
            ProgressiveBitList::with_capacity(1).unwrap().as_ssz_bytes(),
            vec![0b0000_0010],
        );

        assert_eq!(
            ProgressiveBitList::with_capacity(8).unwrap().as_ssz_bytes(),
            vec![0b0000_0000, 0b0000_0001],
        );

        assert_eq!(
            ProgressiveBitList::with_capacity(7).unwrap().as_ssz_bytes(),
            vec![0b1000_0000]
        );

        let mut b = ProgressiveBitList::with_capacity(8).unwrap();
        for i in 0..8 {
            b.set(i, true).unwrap();
        }
        assert_eq!(b.as_ssz_bytes(), vec![255, 0b0000_0001]);

        let mut b = ProgressiveBitList::with_capacity(8).unwrap();
        for i in 0..4 {
            b.set(i, true).unwrap();
        }
        assert_eq!(b.as_ssz_bytes(), vec![0b0000_1111, 0b0000_0001]);

        assert_eq!(
            ProgressiveBitList::with_capacity(16)
                .unwrap()
                .as_ssz_bytes(),
            vec![0b0000_0000, 0b0000_0000, 0b0000_0001]
        );
    }

    #[test]
    fn ssz_decode() {
        assert!(ProgressiveBitList::from_ssz_bytes(&[]).is_err());
        assert!(ProgressiveBitList::from_ssz_bytes(&[0b0000_0000]).is_err());
        assert!(ProgressiveBitList::from_ssz_bytes(&[0b0000_0000, 0b0000_0000]).is_err());

        assert!(ProgressiveBitList::from_ssz_bytes(&[0b0000_0001]).is_ok());
        assert!(ProgressiveBitList::from_ssz_bytes(&[0b0000_0010]).is_ok());
        assert!(ProgressiveBitList::from_ssz_bytes(&[0b0000_0100]).is_ok());

        assert!(ProgressiveBitList::from_ssz_bytes(&[0b0000_0001, 0b0000_0001]).is_ok());
        assert!(ProgressiveBitList::from_ssz_bytes(&[0b0000_0001, 0b0000_0010]).is_ok());
        assert!(ProgressiveBitList::from_ssz_bytes(&[0b0000_0001, 0b0000_0100]).is_ok());
    }

    #[test]
    fn ssz_decode_extra_bytes() {
        assert!(ProgressiveBitList::from_ssz_bytes(&[0b0000_0001, 0b0000_0000]).is_err());
        assert!(ProgressiveBitList::from_ssz_bytes(&[0b1000_0000, 0]).is_err());
        assert!(ProgressiveBitList::from_ssz_bytes(&[0b1000_0000, 0, 0]).is_err());
        assert!(ProgressiveBitList::from_ssz_bytes(&[0b1000_0000, 0, 0, 0, 0]).is_err());
    }

    #[test]
    fn ssz_round_trip() {
        assert_round_trip(ProgressiveBitList::with_capacity(0).unwrap());

        for i in 0..17 {
            assert_round_trip(ProgressiveBitList::with_capacity(i).unwrap());
        }

        let mut b = ProgressiveBitList::with_capacity(1).unwrap();
        b.set(0, true).unwrap();
        assert_round_trip(b);

        for i in 0..16 {
            let mut b = ProgressiveBitList::with_capacity(i).unwrap();
            for j in 0..i {
                if j % 2 == 0 {
                    b.set(j, true).unwrap();
                }
            }
            assert_round_trip(b);

            let mut b = ProgressiveBitList::with_capacity(i).unwrap();
            for j in 0..i {
                b.set(j, true).unwrap();
            }
            assert_round_trip(b);
        }
    }

    fn assert_round_trip<T: Encode + Decode + PartialEq + std::fmt::Debug>(t: T) {
        assert_eq!(T::from_ssz_bytes(&t.as_ssz_bytes()).unwrap(), t);
    }

    #[test]
    fn from_raw_bytes() {
        assert!(ProgressiveBitList::from_raw_bytes(smallvec![0b0000_0000], 0).is_ok());
        assert!(ProgressiveBitList::from_raw_bytes(smallvec![0b0000_0001], 1).is_ok());
        assert!(ProgressiveBitList::from_raw_bytes(smallvec![0b0000_0011], 2).is_ok());
        assert!(ProgressiveBitList::from_raw_bytes(smallvec![0b0000_0111], 3).is_ok());
        assert!(ProgressiveBitList::from_raw_bytes(smallvec![0b0000_1111], 4).is_ok());
        assert!(ProgressiveBitList::from_raw_bytes(smallvec![0b0001_1111], 5).is_ok());
        assert!(ProgressiveBitList::from_raw_bytes(smallvec![0b0011_1111], 6).is_ok());
        assert!(ProgressiveBitList::from_raw_bytes(smallvec![0b0111_1111], 7).is_ok());
        assert!(ProgressiveBitList::from_raw_bytes(smallvec![0b1111_1111], 8).is_ok());

        assert!(ProgressiveBitList::from_raw_bytes(smallvec![0b1111_1111, 0b0000_0001], 9).is_ok());
        assert!(
            ProgressiveBitList::from_raw_bytes(smallvec![0b1111_1111, 0b0000_0011], 10).is_ok()
        );
        assert!(
            ProgressiveBitList::from_raw_bytes(smallvec![0b1111_1111, 0b0000_0111], 11).is_ok()
        );
        assert!(
            ProgressiveBitList::from_raw_bytes(smallvec![0b1111_1111, 0b0000_1111], 12).is_ok()
        );
        assert!(
            ProgressiveBitList::from_raw_bytes(smallvec![0b1111_1111, 0b0001_1111], 13).is_ok()
        );
        assert!(
            ProgressiveBitList::from_raw_bytes(smallvec![0b1111_1111, 0b0011_1111], 14).is_ok()
        );
        assert!(
            ProgressiveBitList::from_raw_bytes(smallvec![0b1111_1111, 0b0111_1111], 15).is_ok()
        );
        assert!(
            ProgressiveBitList::from_raw_bytes(smallvec![0b1111_1111, 0b1111_1111], 16).is_ok()
        );

        for i in 0..8 {
            assert!(ProgressiveBitList::from_raw_bytes(smallvec![], i).is_err());
            assert!(ProgressiveBitList::from_raw_bytes(smallvec![0b1111_1111], i).is_err());
            assert!(
                ProgressiveBitList::from_raw_bytes(smallvec![0b0000_0000, 0b1111_1110], i).is_err()
            );
        }

        assert!(ProgressiveBitList::from_raw_bytes(smallvec![0b0000_0001], 0).is_err());
        assert!(ProgressiveBitList::from_raw_bytes(smallvec![0b0000_0011], 1).is_err());
        assert!(ProgressiveBitList::from_raw_bytes(smallvec![0b0000_0111], 2).is_err());
        assert!(ProgressiveBitList::from_raw_bytes(smallvec![0b0000_1111], 3).is_err());
        assert!(ProgressiveBitList::from_raw_bytes(smallvec![0b0001_1111], 4).is_err());
        assert!(ProgressiveBitList::from_raw_bytes(smallvec![0b0011_1111], 5).is_err());
        assert!(ProgressiveBitList::from_raw_bytes(smallvec![0b0111_1111], 6).is_err());
        assert!(ProgressiveBitList::from_raw_bytes(smallvec![0b1111_1111], 7).is_err());

        assert!(
            ProgressiveBitList::from_raw_bytes(smallvec![0b1111_1111, 0b0000_0001], 8).is_err()
        );
        assert!(
            ProgressiveBitList::from_raw_bytes(smallvec![0b1111_1111, 0b0000_0011], 9).is_err()
        );
        assert!(
            ProgressiveBitList::from_raw_bytes(smallvec![0b1111_1111, 0b0000_0111], 10).is_err()
        );
        assert!(
            ProgressiveBitList::from_raw_bytes(smallvec![0b1111_1111, 0b0000_1111], 11).is_err()
        );
        assert!(
            ProgressiveBitList::from_raw_bytes(smallvec![0b1111_1111, 0b0001_1111], 12).is_err()
        );
        assert!(
            ProgressiveBitList::from_raw_bytes(smallvec![0b1111_1111, 0b0011_1111], 13).is_err()
        );
        assert!(
            ProgressiveBitList::from_raw_bytes(smallvec![0b1111_1111, 0b0111_1111], 14).is_err()
        );
        assert!(
            ProgressiveBitList::from_raw_bytes(smallvec![0b1111_1111, 0b1111_1111], 15).is_err()
        );
    }

    fn test_set_unset(num_bits: usize) {
        let mut bitfield = ProgressiveBitList::with_capacity(num_bits).unwrap();

        for i in 0..=num_bits {
            if i < num_bits {
                // Starts as false
                assert_eq!(bitfield.get(i), Ok(false));
                // Can be set true.
                assert!(bitfield.set(i, true).is_ok());
                assert_eq!(bitfield.get(i), Ok(true));
                // Can be set false
                assert!(bitfield.set(i, false).is_ok());
                assert_eq!(bitfield.get(i), Ok(false));
            } else {
                assert!(bitfield.get(i).is_err());
                assert!(bitfield.set(i, true).is_err());
                assert!(bitfield.get(i).is_err());
            }
        }
    }

    fn test_bytes_round_trip(num_bits: usize) {
        for i in 0..num_bits {
            let mut bitfield = ProgressiveBitList::with_capacity(num_bits).unwrap();
            bitfield.set(i, true).unwrap();

            let bytes = bitfield.clone().into_raw_bytes();
            assert_eq!(bitfield, Bitfield::from_raw_bytes(bytes, num_bits).unwrap());
        }
    }

    #[test]
    fn set_unset() {
        for i in 0..8 * 5 {
            test_set_unset(i)
        }
    }

    #[test]
    fn bytes_round_trip() {
        for i in 0..8 * 5 {
            test_bytes_round_trip(i)
        }
    }

    /// Type-specialised `smallvec` macro for testing.
    macro_rules! bytevec {
        ($($x : expr),* $(,)*) => {
            {
                let __smallvec: SmallVec<[u8; SMALLVEC_LEN]> = smallvec!($($x),*);
                __smallvec
            }
        };
    }

    #[test]
    fn into_raw_bytes() {
        let mut bitfield = ProgressiveBitList::with_capacity(9).unwrap();
        bitfield.set(0, true).unwrap();
        assert_eq!(
            bitfield.clone().into_raw_bytes(),
            bytevec![0b0000_0001, 0b0000_0000]
        );
        bitfield.set(1, true).unwrap();
        assert_eq!(
            bitfield.clone().into_raw_bytes(),
            bytevec![0b0000_0011, 0b0000_0000]
        );
        bitfield.set(2, true).unwrap();
        assert_eq!(
            bitfield.clone().into_raw_bytes(),
            bytevec![0b0000_0111, 0b0000_0000]
        );
        bitfield.set(3, true).unwrap();
        assert_eq!(
            bitfield.clone().into_raw_bytes(),
            bytevec![0b0000_1111, 0b0000_0000]
        );
        bitfield.set(4, true).unwrap();
        assert_eq!(
            bitfield.clone().into_raw_bytes(),
            bytevec![0b0001_1111, 0b0000_0000]
        );
        bitfield.set(5, true).unwrap();
        assert_eq!(
            bitfield.clone().into_raw_bytes(),
            bytevec![0b0011_1111, 0b0000_0000]
        );
        bitfield.set(6, true).unwrap();
        assert_eq!(
            bitfield.clone().into_raw_bytes(),
            bytevec![0b0111_1111, 0b0000_0000]
        );
        bitfield.set(7, true).unwrap();
        assert_eq!(
            bitfield.clone().into_raw_bytes(),
            bytevec![0b1111_1111, 0b0000_0000]
        );
        bitfield.set(8, true).unwrap();
        assert_eq!(
            bitfield.into_raw_bytes(),
            bytevec![0b1111_1111, 0b0000_0001]
        );
    }

    #[test]
    fn highest_set_bit() {
        assert_eq!(
            ProgressiveBitList::with_capacity(16)
                .unwrap()
                .highest_set_bit(),
            None
        );

        assert_eq!(
            ProgressiveBitList::from_raw_bytes(smallvec![0b0000_0001, 0b0000_0000], 16)
                .unwrap()
                .highest_set_bit(),
            Some(0)
        );

        assert_eq!(
            ProgressiveBitList::from_raw_bytes(smallvec![0b0000_0010, 0b0000_0000], 16)
                .unwrap()
                .highest_set_bit(),
            Some(1)
        );

        assert_eq!(
            ProgressiveBitList::from_raw_bytes(smallvec![0b0000_1000], 8)
                .unwrap()
                .highest_set_bit(),
            Some(3)
        );

        assert_eq!(
            ProgressiveBitList::from_raw_bytes(smallvec![0b0000_0000, 0b1000_0000], 16)
                .unwrap()
                .highest_set_bit(),
            Some(15)
        );
    }

    #[test]
    fn intersection() {
        let a = ProgressiveBitList::from_raw_bytes(smallvec![0b1100, 0b0001], 16).unwrap();
        let b = ProgressiveBitList::from_raw_bytes(smallvec![0b1011, 0b1001], 16).unwrap();
        let c = ProgressiveBitList::from_raw_bytes(smallvec![0b1000, 0b0001], 16).unwrap();

        assert_eq!(a.intersection(&b), c);
        assert_eq!(b.intersection(&a), c);
        assert_eq!(a.intersection(&c), c);
        assert_eq!(b.intersection(&c), c);
        assert_eq!(a.intersection(&a), a);
        assert_eq!(b.intersection(&b), b);
        assert_eq!(c.intersection(&c), c);
    }

    #[test]
    fn subset() {
        let a = ProgressiveBitList::from_raw_bytes(smallvec![0b1000, 0b0001], 16).unwrap();
        let b = ProgressiveBitList::from_raw_bytes(smallvec![0b1100, 0b0001], 16).unwrap();
        let c = ProgressiveBitList::from_raw_bytes(smallvec![0b1100, 0b1001], 16).unwrap();

        assert_eq!(a.len(), 16);
        assert_eq!(b.len(), 16);
        assert_eq!(c.len(), 16);

        // a vector is always a subset of itself
        assert!(a.is_subset(&a));
        assert!(b.is_subset(&b));
        assert!(c.is_subset(&c));

        assert!(a.is_subset(&b));
        assert!(a.is_subset(&c));
        assert!(b.is_subset(&c));

        assert!(!b.is_subset(&a));
        assert!(!c.is_subset(&a));
        assert!(!c.is_subset(&b));

        let d = ProgressiveBitList::from_raw_bytes(smallvec![0b1100, 0b1001, 0b1010], 24).unwrap();
        assert!(d.is_subset(&d));

        assert!(a.is_subset(&d));
        assert!(b.is_subset(&d));
        assert!(c.is_subset(&d));

        // A bigger length bitlist cannot be a subset of a smaller length bitlist
        assert!(!d.is_subset(&a));
        assert!(!d.is_subset(&b));
        assert!(!d.is_subset(&c));

        let e = ProgressiveBitList::from_raw_bytes(smallvec![0b1100, 0b1001, 0b0000], 24).unwrap();
        assert!(e.is_subset(&c));
        assert!(c.is_subset(&e));
    }

    #[test]
    fn intersection_diff_length() {
        let a = ProgressiveBitList::from_bytes(smallvec![0b0010_1110, 0b0010_1011]).unwrap();
        let b = ProgressiveBitList::from_bytes(smallvec![0b0010_1101, 0b0000_0001]).unwrap();
        let c = ProgressiveBitList::from_bytes(smallvec![0b0010_1100, 0b0000_0001]).unwrap();
        let d = ProgressiveBitList::from_bytes(smallvec![0b0010_1110, 0b1111_1111, 0b1111_1111])
            .unwrap();

        assert_eq!(a.len(), 13);
        assert_eq!(b.len(), 8);
        assert_eq!(c.len(), 8);
        assert_eq!(d.len(), 23);
        assert_eq!(a.intersection(&b), c);
        assert_eq!(b.intersection(&a), c);
        assert_eq!(a.intersection(&d), a);
        assert_eq!(d.intersection(&a), a);
    }

    #[test]
    fn union() {
        let a = ProgressiveBitList::from_raw_bytes(smallvec![0b1100, 0b0001], 16).unwrap();
        let b = ProgressiveBitList::from_raw_bytes(smallvec![0b1011, 0b1001], 16).unwrap();
        let c = ProgressiveBitList::from_raw_bytes(smallvec![0b1111, 0b1001], 16).unwrap();

        assert_eq!(a.union(&b), c);
        assert_eq!(b.union(&a), c);
        assert_eq!(a.union(&a), a);
        assert_eq!(b.union(&b), b);
        assert_eq!(c.union(&c), c);
    }

    #[test]
    fn union_diff_length() {
        let a = ProgressiveBitList::from_bytes(smallvec![0b0010_1011, 0b0010_1110]).unwrap();
        let b = ProgressiveBitList::from_bytes(smallvec![0b0000_0001, 0b0010_1101]).unwrap();
        let c = ProgressiveBitList::from_bytes(smallvec![0b0010_1011, 0b0010_1111]).unwrap();
        let d = ProgressiveBitList::from_bytes(smallvec![0b0010_1011, 0b1011_1110, 0b1000_1101])
            .unwrap();

        assert_eq!(a.len(), c.len());
        assert_eq!(a.union(&b), c);
        assert_eq!(b.union(&a), c);
        assert_eq!(a.union(&d), d);
        assert_eq!(d.union(&a), d);
    }

    #[test]
    fn difference() {
        let a = ProgressiveBitList::from_raw_bytes(smallvec![0b1100, 0b0001], 16).unwrap();
        let b = ProgressiveBitList::from_raw_bytes(smallvec![0b1011, 0b1001], 16).unwrap();
        let a_b = ProgressiveBitList::from_raw_bytes(smallvec![0b0100, 0b0000], 16).unwrap();
        let b_a = ProgressiveBitList::from_raw_bytes(smallvec![0b0011, 0b1000], 16).unwrap();

        assert_eq!(a.difference(&b), a_b);
        assert_eq!(b.difference(&a), b_a);
        assert!(a.difference(&a).is_zero());
    }

    #[test]
    fn difference_diff_length() {
        let a = ProgressiveBitList::from_raw_bytes(smallvec![0b0110, 0b1100, 0b0011], 24).unwrap();
        let b = ProgressiveBitList::from_raw_bytes(smallvec![0b1011, 0b1001], 16).unwrap();
        let a_b =
            ProgressiveBitList::from_raw_bytes(smallvec![0b0100, 0b0100, 0b0011], 24).unwrap();
        let b_a = ProgressiveBitList::from_raw_bytes(smallvec![0b1001, 0b0001], 16).unwrap();

        assert_eq!(a.difference(&b), a_b);
        assert_eq!(b.difference(&a), b_a);
    }

    #[test]
    fn shift_up() {
        let mut a =
            ProgressiveBitList::from_raw_bytes(smallvec![0b1100_1111, 0b1101_0110], 16).unwrap();
        let b =
            ProgressiveBitList::from_raw_bytes(smallvec![0b1001_1110, 0b1010_1101], 16).unwrap();

        a.shift_up(1).unwrap();
        assert_eq!(a, b);
        a.shift_up(15).unwrap();
        assert!(a.is_zero());

        let mut c =
            ProgressiveBitList::from_raw_bytes(smallvec![0b1100_1111, 0b1101_0110], 16).unwrap();
        c.shift_up(16).unwrap();
        assert!(c.is_zero());
        assert!(c.shift_up(17).is_err());
    }

    #[test]
    fn num_set_bits() {
        let a = ProgressiveBitList::from_raw_bytes(smallvec![0b1100, 0b0001], 16).unwrap();
        let b = ProgressiveBitList::from_raw_bytes(smallvec![0b1011, 0b1001], 16).unwrap();

        assert_eq!(a.num_set_bits(), 3);
        assert_eq!(b.num_set_bits(), 5);
    }

    #[test]
    fn iter() {
        let mut bitfield = ProgressiveBitList::with_capacity(9).unwrap();
        bitfield.set(2, true).unwrap();
        bitfield.set(8, true).unwrap();

        assert_eq!(
            bitfield.iter().collect::<Vec<bool>>(),
            vec![false, false, true, false, false, false, false, false, true]
        );
    }

    #[test]
    fn ssz_bytes_len() {
        for i in 0..64 {
            let mut bitfield = ProgressiveBitList::with_capacity(i).unwrap();
            for j in 0..i {
                bitfield.set(j, true).expect("should set bit in bounds");
            }
            let bytes = bitfield.as_ssz_bytes();
            assert_eq!(bitfield.ssz_bytes_len(), bytes.len(), "i = {}", i);
        }
    }

    // Ensure that the stack size of a ProgressiveBitList is manageable.
    #[test]
    fn size_of() {
        assert_eq!(std::mem::size_of::<ProgressiveBitList>(), SMALLVEC_LEN + 24);
    }

    #[test]
    fn serde_json_round_trip() {
        // Empty bitlist encodes to the single length byte "0x01".
        let empty = ProgressiveBitList::with_capacity(0).unwrap();
        let json = serde_json::to_string(&empty).unwrap();
        assert_eq!(json, "\"0x01\"");
        assert_eq!(
            serde_json::from_str::<ProgressiveBitList>(&json).unwrap(),
            empty
        );

        // A multi-byte case.
        let mut b = ProgressiveBitList::with_capacity(8).unwrap();
        for i in 0..8 {
            b.set(i, true).unwrap();
        }
        let json = serde_json::to_string(&b).unwrap();
        assert_eq!(json, "\"0xff01\"");
        assert_eq!(
            serde_json::from_str::<ProgressiveBitList>(&json).unwrap(),
            b
        );
    }

    #[test]
    fn display() {
        let bitlist =
            ProgressiveBitList::from_raw_bytes(smallvec![0b0011_1111, 0b0001_0101], 15).unwrap();
        assert_eq!("111111001010100", bitlist.to_string());
    }

    #[test]
    fn not() {
        let a =
            ProgressiveBitList::from_raw_bytes(smallvec![0b1010_1010, 0b0000_0101], 12).unwrap();
        let b =
            ProgressiveBitList::from_raw_bytes(smallvec![0b0101_0101, 0b0000_1010], 12).unwrap();

        // `not` inverts every in-bounds bit and masks the bits above `len` (the top 4 bits of the
        // second byte here) back to zero.
        assert_eq!(a.not(), b);
        assert_eq!(b.not(), a);
        assert_eq!(a.not().not(), a);
    }

    #[test]
    fn not_inplace() {
        let mut a =
            ProgressiveBitList::from_raw_bytes(smallvec![0b1010_1010, 0b0000_0101], 12).unwrap();
        let original = a.clone();
        let b =
            ProgressiveBitList::from_raw_bytes(smallvec![0b0101_0101, 0b0000_1010], 12).unwrap();

        a.not_inplace();
        assert_eq!(a, b);
        a.not_inplace();
        assert_eq!(a, original);
    }

    #[cfg(feature = "arbitrary")]
    #[test]
    fn arbitrary_round_trip() {
        use arbitrary::{Arbitrary, Unstructured};

        // A deterministic byte pool to drive the generator.
        let data: Vec<u8> = (0..4096u32)
            .map(|i| i.wrapping_mul(31).wrapping_add(7) as u8)
            .collect();
        let mut u = Unstructured::new(&data);

        for _ in 0..32 {
            let Ok(bitlist) = ProgressiveBitList::arbitrary(&mut u) else {
                break;
            };
            // Every generated value must be valid, no-excess-bits SSZ that round-trips.
            let bytes = bitlist.as_ssz_bytes();
            assert_eq!(ProgressiveBitList::from_ssz_bytes(&bytes).unwrap(), bitlist);
        }
    }

    #[cfg(feature = "context_deserialize")]
    #[test]
    fn context_deserialize_matches_serde() {
        use context_deserialize::ContextDeserialize;

        let mut bitlist = ProgressiveBitList::with_capacity(8).unwrap();
        for i in 0..8 {
            bitlist.set(i, true).unwrap();
        }

        // `context_deserialize` ignores the context and must match plain serde deserialization.
        let json = serde_json::to_string(&bitlist).unwrap();
        let mut deserializer = serde_json::Deserializer::from_str(&json);
        let decoded = ProgressiveBitList::context_deserialize(&mut deserializer, ()).unwrap();

        assert_eq!(decoded, bitlist);
    }

    #[test]
    fn no_limit_is_u64_max() {
        assert_eq!(NoLimit::to_u64(), u64::MAX);
        assert_eq!(ProgressiveBitList::max_len(), None);
        assert_eq!(ProgressiveBitList8::max_len(), Some(8));
        assert_eq!(crate::ProgressiveBitList::<U0>::max_len(), Some(0));
    }

    #[test]
    fn limit_bounds_with_capacity() {
        for i in 0..=8 {
            assert_eq!(ProgressiveBitList8::with_capacity(i).unwrap().len(), i);
        }
        assert_eq!(
            ProgressiveBitList8::with_capacity(9),
            Err(Error::OutOfBounds { i: 9, len: 8 })
        );
        assert!(crate::ProgressiveBitList::<U0>::with_capacity(0).is_ok());
        assert!(crate::ProgressiveBitList::<U0>::with_capacity(1).is_err());
    }

    #[test]
    fn limit_bounds_ssz_decode() {
        // 8 data bits, then the length bit.
        let at_limit = [0b1111_1111, 0b0000_0001];
        // 9 data bits, then the length bit.
        let over_limit = [0b1111_1111, 0b0000_0011];

        let decoded = ProgressiveBitList8::from_ssz_bytes(&at_limit).unwrap();
        assert_eq!(decoded.len(), 8);
        assert_eq!(decoded.as_ssz_bytes(), at_limit);
        assert!(ProgressiveBitList8::from_ssz_bytes(&over_limit).is_err());

        // The unlimited bitlist decodes both.
        assert!(ProgressiveBitList::from_ssz_bytes(&at_limit).is_ok());
        assert_eq!(
            ProgressiveBitList::from_ssz_bytes(&over_limit)
                .unwrap()
                .len(),
            9
        );
    }

    #[test]
    fn limit_does_not_change_encoding() {
        let mut limited = ProgressiveBitList8::with_capacity(5).unwrap();
        let mut unlimited = ProgressiveBitList::with_capacity(5).unwrap();
        for i in [0, 2, 4] {
            limited.set(i, true).unwrap();
            unlimited.set(i, true).unwrap();
        }
        assert_eq!(limited.as_ssz_bytes(), unlimited.as_ssz_bytes());
    }

    #[test]
    fn limit_bounds_json_deserialize() {
        let over_limit =
            serde_json::to_string(&ProgressiveBitList::with_capacity(9).unwrap()).unwrap();
        assert!(serde_json::from_str::<ProgressiveBitList8>(&over_limit).is_err());

        let at_limit =
            serde_json::to_string(&ProgressiveBitList::with_capacity(8).unwrap()).unwrap();
        assert_eq!(
            serde_json::from_str::<ProgressiveBitList8>(&at_limit)
                .unwrap()
                .len(),
            8
        );
    }

    #[test]
    fn limited_union_and_intersection_stay_within_limit() {
        let a = ProgressiveBitList8::with_capacity(8).unwrap();
        let b = ProgressiveBitList8::with_capacity(3).unwrap();
        assert_eq!(a.union(&b).len(), 8);
        assert_eq!(a.intersection(&b).len(), 3);
    }

    #[cfg(feature = "arbitrary")]
    #[test]
    fn limit_bounds_arbitrary() {
        use arbitrary::{Arbitrary, Unstructured};

        let data = [0xff; 4096];
        let mut u = Unstructured::new(&data);
        // `Unstructured` keeps returning `Ok` after the data runs out, so an `Err` here means the
        // `arbitrary` impl made an over-limit length.
        for _ in 0..32 {
            let bitlist = ProgressiveBitList8::arbitrary(&mut u).unwrap();
            assert!(bitlist.len() <= 8);
        }
    }

    #[test]
    fn uint_macro_reads_binary_digits() {
        use typenum::{U1, U5, U6};
        let _: PhantomData<U1> = PhantomData::<uint!(1)>;
        let _: PhantomData<U5> = PhantomData::<uint!(1 0 1)>;
        let _: PhantomData<U6> = PhantomData::<uint!(1 1 0)>;
    }

    #[test]
    fn no_limit_matches_typenum_arithmetic() {
        use typenum::{Double, Sub1, U9223372036854775808};
        // Compiles only if the literal is the exact type that typenum arithmetic produces.
        let _: PhantomData<NoLimit> = PhantomData::<Sub1<Double<U9223372036854775808>>>;
    }

    #[test]
    fn clone_zeroed() {
        let mut bitlist = ProgressiveBitList8::with_capacity(8).unwrap();
        bitlist.set(0, true).unwrap();
        bitlist.set(7, true).unwrap();
        let zeroed = bitlist.clone_zeroed();
        assert_eq!(zeroed.len(), 8);
        assert!(zeroed.is_zero());

        let empty = crate::ProgressiveBitList::<U0>::with_capacity(0).unwrap();
        assert!(empty.clone_zeroed().is_empty());

        let mut unlimited = ProgressiveBitList::with_capacity(100).unwrap();
        unlimited.set(99, true).unwrap();
        let zeroed = unlimited.clone_zeroed();
        assert_eq!(zeroed.len(), 100);
        assert!(zeroed.is_zero());
    }

    #[test]
    fn into_bytes_adds_length_bit() {
        let mut bitlist = ProgressiveBitList8::with_capacity(4).unwrap();
        assert_eq!(bitlist.clone().into_bytes().as_slice(), [0b0001_0000]);
        bitlist.set(0, true).unwrap();
        bitlist.set(3, true).unwrap();
        assert_eq!(bitlist.clone().into_bytes().as_slice(), [0b0001_1001]);

        let full = ProgressiveBitList8::from_bytes(smallvec![0xff, 0b0000_0001]).unwrap();
        assert_eq!(full.into_bytes().as_slice(), [0xff, 0b0000_0001]);
    }

    #[test]
    fn is_not_ssz_fixed_len() {
        assert!(!<ProgressiveBitList as Encode>::is_ssz_fixed_len());
        assert!(!<ProgressiveBitList as Decode>::is_ssz_fixed_len());
        assert!(!<ProgressiveBitList8 as Encode>::is_ssz_fixed_len());
        assert!(!<ProgressiveBitList8 as Decode>::is_ssz_fixed_len());
    }

    #[test]
    fn limit_bounds_from_bytes() {
        assert_eq!(
            ProgressiveBitList8::from_bytes(smallvec![0xff, 0b0000_0011]),
            Err(Error::OutOfBounds { i: 9, len: 8 })
        );
        assert_eq!(
            crate::ProgressiveBitList::<U0>::from_bytes(smallvec![0b0000_0010]),
            Err(Error::OutOfBounds { i: 1, len: 0 })
        );
    }

    #[cfg(feature = "context_deserialize")]
    #[test]
    fn limit_bounds_context_deserialize() {
        use context_deserialize::ContextDeserialize;

        let over_limit = serde_json::Value::String("0xff03".to_string());
        assert!(ProgressiveBitList8::context_deserialize(over_limit, ()).is_err());

        let at_limit = serde_json::Value::String("0xff01".to_string());
        let decoded = ProgressiveBitList8::context_deserialize(at_limit, ()).unwrap();
        assert_eq!(decoded.len(), 8);
    }
}

/// Property tests for `ProgressiveBitList`, with and without a limit.
#[cfg(test)]
mod progressive_bitlist_proptest {
    use super::*;
    use proptest::prelude::*;
    use typenum::U64;

    type Unlimited = crate::ProgressiveBitList;
    type Limited = crate::ProgressiveBitList<U64>;
    const LIMIT: usize = 64;

    /// Builds a bitlist with the given bits.
    fn build<N: Unsigned + Clone>(bits: &[bool]) -> Result<Bitfield<Progressive<N>>, Error> {
        let mut bitlist = Bitfield::<Progressive<N>>::with_capacity(bits.len())?;
        for (i, bit) in bits.iter().enumerate() {
            bitlist.set(i, *bit)?;
        }
        Ok(bitlist)
    }

    fn bits_of<N: Unsigned + Clone>(bitlist: &Bitfield<Progressive<N>>) -> Vec<bool> {
        bitlist.iter().collect()
    }

    proptest! {
        #[test]
        fn with_capacity_respects_limit(len in 0..=LIMIT * 4) {
            prop_assert_eq!(Limited::with_capacity(len).is_ok(), len <= LIMIT);
            prop_assert!(Unlimited::with_capacity(len).is_ok());
        }

        #[test]
        fn ssz_round_trip_unlimited(bits in prop::collection::vec(any::<bool>(), 0..2048)) {
            let bitlist = build::<NoLimit>(&bits).unwrap();
            let bytes = bitlist.as_ssz_bytes();
            prop_assert_eq!(bytes.len(), bitlist.ssz_bytes_len());
            let decoded = Unlimited::from_ssz_bytes(&bytes).unwrap();
            prop_assert_eq!(bits_of(&decoded), bits);
            prop_assert_eq!(decoded, bitlist);
        }

        #[test]
        fn ssz_round_trip_limited(bits in prop::collection::vec(any::<bool>(), 0..=LIMIT)) {
            let bitlist = build::<U64>(&bits).unwrap();
            let decoded = Limited::from_ssz_bytes(&bitlist.as_ssz_bytes()).unwrap();
            prop_assert_eq!(bits_of(&decoded), bits);
            prop_assert_eq!(decoded, bitlist);
        }

        #[test]
        fn limit_does_not_change_encoding(bits in prop::collection::vec(any::<bool>(), 0..=LIMIT)) {
            let limited = build::<U64>(&bits).unwrap();
            let unlimited = build::<NoLimit>(&bits).unwrap();
            prop_assert_eq!(limited.as_ssz_bytes(), unlimited.as_ssz_bytes());
            prop_assert_eq!(limited.clone().into_bytes(), unlimited.clone().into_bytes());
            prop_assert_eq!(
                serde_json::to_string(&limited).unwrap(),
                serde_json::to_string(&unlimited).unwrap()
            );
        }

        /// The limited decoders accept a valid encoding if and only if it is within the limit.
        #[test]
        fn decode_respects_limit(bits in prop::collection::vec(any::<bool>(), 0..=LIMIT * 4)) {
            let within = bits.len() <= LIMIT;
            let unlimited = build::<NoLimit>(&bits).unwrap();

            let ssz = unlimited.as_ssz_bytes();
            let decoded = Limited::from_ssz_bytes(&ssz);
            prop_assert_eq!(decoded.is_ok(), within);
            if let Ok(decoded) = decoded {
                prop_assert_eq!(decoded.as_ssz_bytes(), ssz);
            }

            let raw = unlimited.clone().into_bytes();
            prop_assert_eq!(Limited::from_bytes(raw).is_ok(), within);

            let json = serde_json::to_string(&unlimited).unwrap();
            prop_assert_eq!(serde_json::from_str::<Limited>(&json).is_ok(), within);
        }

        /// Any bytes either fail to decode, or decode to a bitlist within the limit that
        /// encodes back to the same bytes.
        #[test]
        fn decode_arbitrary_bytes(bytes in prop::collection::vec(any::<u8>(), 0..=LIMIT / 4)) {
            if let Ok(decoded) = Limited::from_ssz_bytes(&bytes) {
                prop_assert!(decoded.len() <= LIMIT);
                prop_assert_eq!(decoded.as_ssz_bytes(), bytes.clone());
            }
            if let Ok(decoded) = Unlimited::from_ssz_bytes(&bytes) {
                prop_assert_eq!(decoded.as_ssz_bytes(), bytes);
            }
        }

        #[test]
        fn json_round_trip(bits in prop::collection::vec(any::<bool>(), 0..=LIMIT)) {
            let bitlist = build::<U64>(&bits).unwrap();
            let json = serde_json::to_string(&bitlist).unwrap();
            prop_assert_eq!(serde_json::from_str::<Limited>(&json).unwrap(), bitlist);
        }

        #[test]
        fn union_and_intersection(
            a in prop::collection::vec(any::<bool>(), 0..=LIMIT),
            b in prop::collection::vec(any::<bool>(), 0..=LIMIT),
        ) {
            let la = build::<U64>(&a).unwrap();
            let lb = build::<U64>(&b).unwrap();

            let union = la.union(&lb);
            prop_assert_eq!(union.len(), a.len().max(b.len()));
            for i in 0..union.len() {
                let expected = a.get(i).copied().unwrap_or(false) || b.get(i).copied().unwrap_or(false);
                prop_assert_eq!(union.get(i).unwrap(), expected);
            }

            let intersection = la.intersection(&lb);
            prop_assert_eq!(intersection.len(), a.len().min(b.len()));
            for i in 0..intersection.len() {
                prop_assert_eq!(intersection.get(i).unwrap(), a[i] && b[i]);
            }

            // Both results are within the limit, so they survive a limited decode.
            prop_assert_eq!(Limited::from_ssz_bytes(&union.as_ssz_bytes()).unwrap(), union);
            prop_assert_eq!(
                Limited::from_ssz_bytes(&intersection.as_ssz_bytes()).unwrap(),
                intersection
            );
        }

        #[test]
        fn clone_zeroed_keeps_length(bits in prop::collection::vec(any::<bool>(), 0..=LIMIT)) {
            let bitlist = build::<U64>(&bits).unwrap();
            let zeroed = bitlist.clone_zeroed();
            prop_assert_eq!(zeroed.len(), bits.len());
            prop_assert!(zeroed.is_zero());
        }
    }
}
