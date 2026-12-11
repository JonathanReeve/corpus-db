/// Deterministic 64-permutation MinHash over 5-word shingles for cross-corpus deduplication
/// and translation separation.
const NUM_HASHES: usize = 64;
const SHINGLE_WORDS: usize = 5;

/// Compute a 64-hash MinHash signature (serialized as 128-byte / 256-hex-char compact digest,
/// using the top 32 bits of each permutation) over normalized words of `text`.
pub fn compute_minhash_hex(text: &str) -> String {
    let sig = compute_minhash(text);
    let mut bytes = Vec::with_capacity(NUM_HASHES * 4);
    for v in sig {
        bytes.extend_from_slice(&v.to_be_bytes());
    }
    hex::encode(bytes)
}

pub fn compute_minhash(text: &str) -> [u32; NUM_HASHES] {
    let words: Vec<String> = text
        .split(|c: char| !c.is_alphanumeric())
        .filter(|w| !w.is_empty())
        .map(|w| w.to_ascii_lowercase())
        .collect();

    if words.is_empty() {
        return [0u32; NUM_HASHES];
    }

    let mut mins = [u32::MAX; NUM_HASHES];
    let window = SHINGLE_WORDS.min(words.len());

    // Sample up to first 4,000 + middle 4,000 shingles for bounded O(1) cost on huge books.
    let total_shingles = words.len() - window + 1;
    let mut process_shingle = |start: usize| {
        let h = fnv1a_64_words(&words[start..start + window]);
        for (i, min_slot) in mins.iter_mut().enumerate() {
            let permuted = splitmix64(h ^ (i as u64).wrapping_mul(0x9E37_79B9_7F4A_7C15));
            let val = (permuted >> 32) as u32;
            if val < *min_slot {
                *min_slot = val;
            }
        }
    };

    if total_shingles <= 8_000 {
        for start in 0..total_shingles {
            process_shingle(start);
        }
    } else {
        for start in 0..4_000 {
            process_shingle(start);
        }
        let mid_start = total_shingles / 2;
        let mid_end = (mid_start + 4_000).min(total_shingles);
        for start in mid_start..mid_end {
            process_shingle(start);
        }
    }

    mins
}

/// Estimate Jaccard similarity between two MinHash hex signatures in `[0.0, 1.0]`.
pub fn estimate_jaccard_hex(a_hex: &str, b_hex: &str) -> Option<f64> {
    let a = hex::decode(a_hex).ok()?;
    let b = hex::decode(b_hex).ok()?;
    if a.len() != NUM_HASHES * 4 || b.len() != NUM_HASHES * 4 {
        return None;
    }
    let mut matches = 0usize;
    for i in 0..NUM_HASHES {
        let off = i * 4;
        if a[off..off + 4] == b[off..off + 4] {
            matches += 1;
        }
    }
    Some(matches as f64 / NUM_HASHES as f64)
}

fn fnv1a_64_words(slice: &[String]) -> u64 {
    let mut hash: u64 = 0xcbf2_9ce4_8422_2325;
    for (idx, word) in slice.iter().enumerate() {
        if idx > 0 {
            hash ^= b' ' as u64;
            hash = hash.wrapping_mul(0x0000_0100_0000_01b3);
        }
        for b in word.as_bytes() {
            hash ^= u64::from(*b);
            hash = hash.wrapping_mul(0x0000_0100_0000_01b3);
        }
    }
    hash
}

fn splitmix64(mut x: u64) -> u64 {
    x = x.wrapping_add(0x9E37_79B9_7F4A_7C15);
    let mut z = x;
    z = (z ^ (z >> 30)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
    z = (z ^ (z >> 27)).wrapping_mul(0x94D0_49BB_1331_11EB);
    z ^ (z >> 31)
}
