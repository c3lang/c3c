module std::hash::hmac <HashAlg, HASH_BYTES, BLOCK_BYTES>;

<*
 HKDF-Extract (RFC 5869 section 2.2). Extracts a fixed-length
 pseudorandom key from the input keying material.

 An empty salt is equivalent to HASH_BYTES zero octets.
 A random salt of HASH_BYTES length is recommended when available.

 @param [in] ikm : "Input keying material"
 @param [in] salt : "Optional salt, any length"
 @return "The pseudorandom key (PRK)"
*>
fn char[HASH_BYTES] hkdf_extract(char[] ikm, char[] salt = { })
{
	Hmac hmac @noinit;
	defer hmac.clear();

	hmac.init(salt);
	hmac.update(ikm);
	return hmac.final();
}

<*
 HKDF-Expand (RFC 5869 section 2.3). Fills `okm` entirely.

 `prk` should be obtained from `hkdf_extract`, or be an existing
 cryptographically strong key (RFC 5869 section 3.3).

 @param [in] prk : "Pseudorandom key, at least HASH_BYTES bytes long"
 @param [out] okm : "Output keying material"
 @param [in] info : "Optional application-specific context information"

 @require prk.len >= HASH_BYTES : "PRK must be at least one hash output long"
 @require okm.len <= 255 * HASH_BYTES : "Output is too large"
 @require okm.ptr + okm.len <= prk.ptr || prk.ptr + prk.len <= okm.ptr : "okm must not overlap prk"
 @require info.len == 0 || okm.ptr + okm.len <= info.ptr || info.ptr + info.len <= okm.ptr : "okm must not overlap info"
*>
fn void hkdf_expand(char[] prk, char[] okm, char[] info = { })
{
	sz n = (okm.len + HASH_BYTES - 1) / HASH_BYTES;
	sz offset = 0;

	char[HASH_BYTES] previous_t;
	defer mem::zero_volatile(&previous_t);

	Hmac keyed @noinit;
	defer keyed.clear();
	keyed.init(prk);

	for (sz i = 1; i <= n; i++)
	{
		Hmac hmac = keyed;
		defer hmac.clear();

		if (i > 1) hmac.update(&previous_t);

		hmac.update(info);
		char counter = (char)i;
		hmac.update((&counter)[:1]);
		previous_t = hmac.final();

		sz remaining = okm.len - offset;
		sz copy_len = remaining < HASH_BYTES ? remaining : HASH_BYTES;

		okm[offset:copy_len] = previous_t[:copy_len];
		offset += copy_len;
	}
}

<*
 HKDF (RFC 5869): Extract then Expand. Zeroes the intermediate PRK before returning.

 @param [in] ikm : "Input keying material"
 @param [out] okm : "Output keying material"
 @param [in] salt : "Optional salt, any length"
 @param [in] info : "Optional application-specific context information"

 @require okm.len <= 255 * HASH_BYTES : "Output is too large"
*>
fn void hkdf(char[] ikm, char[] okm, char[] salt = { }, char[] info = { })
{
	char[HASH_BYTES] prk = hkdf_extract(ikm, salt);
	defer mem::zero_volatile(&prk);

	hkdf_expand(&prk, okm, info);
}
