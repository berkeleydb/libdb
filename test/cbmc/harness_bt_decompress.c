/*-
 * Copyright (c) 2026 libdb contributors.  All rights reserved.
 *
 * SPDX-License-Identifier: Sleepycat
 *
 * See the file LICENSE for redistribution information.
 */

/*
 * CBMC harness: __bam_defdecompress (src/btree/bt_compress.c) -- the default
 * btree compressed-key/data decoder.  (RFC 0025 target B1.)
 *
 * A compressed btree's pages are a TRUST BOUNDARY: they come from disk, so a
 * corrupt or hostile file reaches this decoder.  It must never read outside
 * the compressed buffer [compressed->data, compressed->data + compressed->size)
 * nor outside prevKey->data / prevData->data, and never write past
 * destKey->ulen / destData->ulen.
 *
 *   SAFETY PROPERTY (checked by CBMC's --bounds-check + --pointer-check):
 *     for ANY compressed bytes of size 0..COMPMAX, ANY prevKey/prevData of
 *     size 0..PREVMAX, and dest buffers with nondet ulen 0..DESTMAX, no read
 *     or write ever leaves its object.
 *
 * Each buffer is allocated at EXACTLY its claimed size (malloc(size)), so any
 * byte read past compressed->size -- or past prevKey/prevData->size, or any
 * byte written past dest ulen -- is an out-of-object access CBMC reports.
 *
 * What is modelled / stubbed:
 *   - DBT / DB structs: mirror src/dbinc/db.in (only the fields the function
 *     touches: data, size, ulen).
 *   - COMPQUIET: a no-op, as in db_int.h.
 *   - the varint decoders __db_decompress_count_int / __db_decompress_int32.
 *     Their full arithmetic (the 256-entry size table, the 9-way byte
 *     shuffle) is proved separately by harness_varint.c against the REAL
 *     src/common/db_compint.c -- re-exploring it here blows the SAT formula
 *     past the 5-minute suite budget.  What matters for THIS proof is the
 *     memory footprint each helper touches, so the models below read
 *     EXACTLY the real bytes: __db_decompress_count_int reads buf[0] and
 *     returns a width 1..9; __db_decompress_int32 reads buf[0..width-1] and
 *     returns width.  The over-read B1 proves is precisely that
 *     __bam_defdecompress calls these BEFORE checking the buffer is long
 *     enough, so faithfully reproducing their read span is what the proof
 *     needs.  (The widths come from the real size table, abstracted to a
 *     nondet 1..9, which is a superset of the real behaviour.)
 *
 * The decoder body is copied VERBATIM from src/btree/bt_compress.c between the
 * BEGIN/END markers below (guarded by check_copies.sh).
 *
 * Bound: compressed <= COMPMAX (16) bytes, prevKey/prevData <= PREVMAX (8)
 *        bytes, dest ulen <= DESTMAX (16).  The function is loop-free.
 *
 * ===========================================================================
 * BUG FOUND AND FIXED (#264): the decoder read each varint's first byte via
 *   __db_decompress_count_int(s)  BEFORE checking  size > compressed->size,
 * read *s (the magic byte) with no size check at all when size == 0, and
 * summed the decoded prefix and suffix without bounding them.  On a
 * truncated/corrupt compressed item that over-read past compressed->size.
 * The copy below is the fixed code and verifies; -DB1_ORIG builds the old
 * decoder, which must fail, and -DB1_NO_WRAP_CHECK drops the wrap checks,
 * which must fail too.  See README.md "BUG FOUND".
 * ===========================================================================
 */

#include <stdint.h>
#include <stdlib.h>
#include <string.h>

typedef uint8_t  u_int8_t;
typedef uint16_t u_int16_t;
typedef uint32_t u_int32_t;
typedef uint64_t u_int64_t;
typedef uint32_t db_pgno_t;

#define EINVAL          22
#define UINT32_MAX      4294967295U
#define DB_BUFFER_SMALL (-30999)

/* CMP_INT_SPARE_VAL: db_int.h value (the duplicate-value magic byte). */
#define CMP_INT_SPARE_VAL 0xFC

#define COMPQUIET(x, v) do { (x) = (v); } while (0)

/* DBT: only the fields __bam_defdecompress touches, at the real layout. */
typedef struct __db_dbt {
	void     *data;
	u_int32_t size;
	u_int32_t ulen;
	u_int32_t dlen;
	u_int32_t doff;
} DBT;

typedef struct __db { int unused; } DB;

u_int32_t nondet_u32(void);

/*
 * Varint read-footprint models.  See the header comment: these read EXACTLY
 * the bytes the real db_compint.c decoders read (buf[0] for the count; the
 * leading `width` bytes for the int32), so CBMC sees the identical
 * out-of-buffer accesses, while the real arithmetic is verified by
 * harness_varint.c.  The width is the REAL size table from db_compint.c
 * (__db_marshaled_int_size), so count_int and int32 agree on the width for
 * the same leading byte, exactly as the real code does.
 */
static const u_int8_t varint_size_tab[256] = {
	1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,
	1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,
	1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,
	1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,
	2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,
	2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,
	3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,3,
	4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,4,5,5,5,5,5,5,5,5,6,7,8,9,0xFF,0xFF,0xFF,0xFF
};

static u_int32_t varint_width(const u_int8_t *buf)
{
	u_int8_t c = buf[0];          /* the real count_int reads buf[0] */
	u_int32_t w = varint_size_tab[c];
	/* 0xFF table entries are spare/magic bytes; the caller never reaches
	 * them on the non-magic paths, but clamp so the read loop is bounded. */
	if (w == 0xFF)
		w = 1;
	return (w);
}

static u_int32_t __db_decompress_count_int(const u_int8_t *buf)
{
	return (varint_width(buf));
}

static int __db_decompress_int32(const u_int8_t *buf, u_int32_t *i)
{
	u_int32_t w = varint_width(buf);
	u_int32_t k;
	u_int8_t sink = 0;
	/* The real int32 decoder reads the leading `w` bytes of buf. */
	for (k = 0; k < w; k++)
		sink ^= buf[k];
	(void)sink;
	/*
	 * The decoded VALUE is any u32: a 5-byte varint reaches UINT32_MAX,
	 * and the bytes come from disk.  An earlier model returned a value
	 * built from the bytes read, which never exceeded ~2^17, so the proof
	 * could not see prefix + suffix wrap.
	 */
	*i = nondet_u32();
	return ((int)w);
}

/* ------------------------------------------------------------------------ */
#ifdef B1_ORIG
/*
 * The decoder before the fix (#264, 2e99a1f84 + e067d6507): it reads each
 * varint's leading byte, and the magic byte at offset 0, before checking
 * the buffer length, and it never bounds the decoded prefix and suffix.
 * The b1-orig sabotage arm runs it and must fail.
 */
static int
b1_orig_defdecompress(dbp, prevKey, prevData, compressed, destKey, destData)
	DB *dbp;
	const DBT *prevKey, *prevData;
	DBT *compressed, *destKey, *destData;
{
	u_int8_t *s, *d;
	u_int32_t prefix, suffix, size;

	COMPQUIET(dbp, NULL);

	/*
	 * Check for the magic identifying byte, that tells us that this is a
	 * compressed duplicate value.
	 */
	s = (u_int8_t*)compressed->data;
	if (*s == CMP_INT_SPARE_VAL) {
		++s;
		size = 1;

		/* Unmarshal prefix and suffix */
		size += __db_decompress_count_int(s);
		if (size > compressed->size)
			return (EINVAL);
		s += __db_decompress_int32(s, &prefix);

		size += __db_decompress_count_int(s);
		if (size > compressed->size)
			return (EINVAL);
		s += __db_decompress_int32(s, &suffix);

		/* Check destination lengths */
		destKey->size = prevKey->size;
		destData->size = prefix + suffix;
		if (destKey->size > destKey->ulen ||
			destData->size > destData->ulen)
			return (DB_BUFFER_SMALL);

		/* Write the key */
		memcpy(destKey->data, prevKey->data, destKey->size);

		/* Write the prefix */
		if (prefix > prevData->size)
			return (EINVAL);
		d = (u_int8_t*)destData->data;
		memcpy(d, prevData->data, prefix);
		d += prefix;

		/* Write the suffix */
		size += suffix;
		if (size > compressed->size)
			return (EINVAL);
		memcpy(d, s, suffix);
		s += suffix;

		/* Return bytes read */
		compressed->size = (u_int32_t)(s - (u_int8_t*)compressed->data);
		return (0);
	}

	/* Unmarshal prefix, suffix and data length */
	size = __db_decompress_count_int(s);
	if (size > compressed->size)
		return (EINVAL);
	s += __db_decompress_int32(s, &prefix);

	size += __db_decompress_count_int(s);
	if (size > compressed->size)
		return (EINVAL);
	s += __db_decompress_int32(s, &suffix);

	size += __db_decompress_count_int(s);
	if (size > compressed->size)
		return (EINVAL);
	s += __db_decompress_int32(s, &destData->size);

	/* Check destination lengths */
	destKey->size = prefix + suffix;
	if (destKey->size > destKey->ulen || destData->size > destData->ulen)
		return (DB_BUFFER_SMALL);

	/* Write the prefix */
	if (prefix > prevKey->size)
		return (EINVAL);
	d = (u_int8_t*)destKey->data;
	memcpy(d, prevKey->data, prefix);
	d += prefix;

	/* Write the suffix */
	size += suffix;
	if (size > compressed->size)
		return (EINVAL);
	memcpy(d, s, suffix);
	s += suffix;

	/* Write the data */
	size += destData->size;
	if (size > compressed->size)
		return (EINVAL);
	memcpy(destData->data, s, destData->size);
	s += destData->size;

	/* Return bytes read */
	compressed->size = (u_int32_t)(s - (u_int8_t*)compressed->data);
	return (0);
}
#endif /* B1_ORIG */

#ifdef B1_NO_WRAP_CHECK
/*
 * The engine decoder with the prefix/suffix wrap checks (e067d6507) removed.
 * The b1-wrap sabotage arm runs it and must fail; keep it in step with the
 * verbatim copy below apart from the two removed checks.
 */
static int
b1_nowrap_defdecompress(dbp, prevKey, prevData, compressed, destKey, destData)
	DB *dbp;
	const DBT *prevKey, *prevData;
	DBT *compressed, *destKey, *destData;
{
	u_int8_t *s, *d;
	u_int32_t prefix, suffix, size;

	COMPQUIET(dbp, NULL);

	/*
	 * Check for the magic identifying byte, that tells us that this is a
	 * compressed duplicate value.
	 *
	 * A compressed item comes from a btree page, i.e. from disk, so it is a
	 * trust boundary: a corrupt or truncated item must be rejected, not
	 * over-read.  Each __db_decompress_count_int/_int32 below dereferences
	 * the byte at the current offset, so that offset must be proven < the
	 * compressed buffer BEFORE the read -- otherwise a short item over-reads
	 * its lookahead byte (and *s over-reads a zero-length item).
	 */
	if (compressed->size < 1)
		return (EINVAL);
	s = (u_int8_t*)compressed->data;
	if (*s == CMP_INT_SPARE_VAL) {
		++s;
		size = 1;

		/* Unmarshal prefix and suffix */
		if (size >= compressed->size)
			return (EINVAL);
		size += __db_decompress_count_int(s);
		if (size > compressed->size)
			return (EINVAL);
		s += __db_decompress_int32(s, &prefix);

		if (size >= compressed->size)
			return (EINVAL);
		size += __db_decompress_count_int(s);
		if (size > compressed->size)
			return (EINVAL);
		s += __db_decompress_int32(s, &suffix);

		/*
		 * prefix and suffix are from disk too: bound them before any
		 * sum, or prefix + suffix and size + suffix wrap and the copies
		 * below run with a huge length.
		 */

		/* Check destination lengths */
		destKey->size = prevKey->size;
		destData->size = prefix + suffix;
		if (destKey->size > destKey->ulen ||
			destData->size > destData->ulen)
			return (DB_BUFFER_SMALL);

		/* Write the key */
		memcpy(destKey->data, prevKey->data, destKey->size);

		/* Write the prefix */
		if (prefix > prevData->size)
			return (EINVAL);
		d = (u_int8_t*)destData->data;
		memcpy(d, prevData->data, prefix);
		d += prefix;

		/* Write the suffix */
		size += suffix;
		if (size > compressed->size)
			return (EINVAL);
		memcpy(d, s, suffix);
		s += suffix;

		/* Return bytes read */
		compressed->size = (u_int32_t)(s - (u_int8_t*)compressed->data);
		return (0);
	}

	/* Unmarshal prefix, suffix and data length (s[0] is covered by the
	 * compressed->size >= 1 check above). */
	size = __db_decompress_count_int(s);
	if (size > compressed->size)
		return (EINVAL);
	s += __db_decompress_int32(s, &prefix);

	if (size >= compressed->size)
		return (EINVAL);
	size += __db_decompress_count_int(s);
	if (size > compressed->size)
		return (EINVAL);
	s += __db_decompress_int32(s, &suffix);

	if (size >= compressed->size)
		return (EINVAL);
	size += __db_decompress_count_int(s);
	if (size > compressed->size)
		return (EINVAL);
	s += __db_decompress_int32(s, &destData->size);

	/* As above: bound the on-disk lengths before any sum can wrap. */

	/* Check destination lengths */
	destKey->size = prefix + suffix;
	if (destKey->size > destKey->ulen || destData->size > destData->ulen)
		return (DB_BUFFER_SMALL);

	/* Write the prefix */
	if (prefix > prevKey->size)
		return (EINVAL);
	d = (u_int8_t*)destKey->data;
	memcpy(d, prevKey->data, prefix);
	d += prefix;

	/* Write the suffix */
	size += suffix;
	if (size > compressed->size)
		return (EINVAL);
	memcpy(d, s, suffix);
	s += suffix;

	/* Write the data */
	size += destData->size;
	if (size > compressed->size)
		return (EINVAL);
	memcpy(destData->data, s, destData->size);
	s += destData->size;

	/* Return bytes read */
	compressed->size = (u_int32_t)(s - (u_int8_t*)compressed->data);
	return (0);
}
#endif /* B1_NO_WRAP_CHECK */

/* --- BEGIN verbatim copy of __bam_defdecompress from src/btree/bt_compress.c --- */
int
__bam_defdecompress(dbp, prevKey, prevData, compressed, destKey, destData)
	DB *dbp;
	const DBT *prevKey, *prevData;
	DBT *compressed, *destKey, *destData;
{
	u_int8_t *s, *d;
	u_int32_t prefix, suffix, size;

	COMPQUIET(dbp, NULL);

	/*
	 * Check for the magic identifying byte, that tells us that this is a
	 * compressed duplicate value.
	 *
	 * A compressed item comes from a btree page, i.e. from disk, so it is a
	 * trust boundary: a corrupt or truncated item must be rejected, not
	 * over-read.  Each __db_decompress_count_int/_int32 below dereferences
	 * the byte at the current offset, so that offset must be proven < the
	 * compressed buffer BEFORE the read -- otherwise a short item over-reads
	 * its lookahead byte (and *s over-reads a zero-length item).
	 */
	if (compressed->size < 1)
		return (EINVAL);
	s = (u_int8_t*)compressed->data;
	if (*s == CMP_INT_SPARE_VAL) {
		++s;
		size = 1;

		/* Unmarshal prefix and suffix */
		if (size >= compressed->size)
			return (EINVAL);
		size += __db_decompress_count_int(s);
		if (size > compressed->size)
			return (EINVAL);
		s += __db_decompress_int32(s, &prefix);

		if (size >= compressed->size)
			return (EINVAL);
		size += __db_decompress_count_int(s);
		if (size > compressed->size)
			return (EINVAL);
		s += __db_decompress_int32(s, &suffix);

		/*
		 * prefix and suffix are from disk too: bound them before any
		 * sum, or prefix + suffix and size + suffix wrap and the copies
		 * below run with a huge length.
		 */
		if (prefix > prevData->size ||
		    suffix > compressed->size - size ||
		    suffix > UINT32_MAX - prefix)
			return (EINVAL);

		/* Check destination lengths */
		destKey->size = prevKey->size;
		destData->size = prefix + suffix;
		if (destKey->size > destKey->ulen ||
			destData->size > destData->ulen)
			return (DB_BUFFER_SMALL);

		/* Write the key */
		memcpy(destKey->data, prevKey->data, destKey->size);

		/* Write the prefix */
		if (prefix > prevData->size)
			return (EINVAL);
		d = (u_int8_t*)destData->data;
		memcpy(d, prevData->data, prefix);
		d += prefix;

		/* Write the suffix */
		size += suffix;
		if (size > compressed->size)
			return (EINVAL);
		memcpy(d, s, suffix);
		s += suffix;

		/* Return bytes read */
		compressed->size = (u_int32_t)(s - (u_int8_t*)compressed->data);
		return (0);
	}

	/* Unmarshal prefix, suffix and data length (s[0] is covered by the
	 * compressed->size >= 1 check above). */
	size = __db_decompress_count_int(s);
	if (size > compressed->size)
		return (EINVAL);
	s += __db_decompress_int32(s, &prefix);

	if (size >= compressed->size)
		return (EINVAL);
	size += __db_decompress_count_int(s);
	if (size > compressed->size)
		return (EINVAL);
	s += __db_decompress_int32(s, &suffix);

	if (size >= compressed->size)
		return (EINVAL);
	size += __db_decompress_count_int(s);
	if (size > compressed->size)
		return (EINVAL);
	s += __db_decompress_int32(s, &destData->size);

	/* As above: bound the on-disk lengths before any sum can wrap. */
	if (prefix > prevKey->size ||
	    suffix > compressed->size - size ||
	    suffix > UINT32_MAX - prefix ||
	    destData->size > compressed->size - size - suffix)
		return (EINVAL);

	/* Check destination lengths */
	destKey->size = prefix + suffix;
	if (destKey->size > destKey->ulen || destData->size > destData->ulen)
		return (DB_BUFFER_SMALL);

	/* Write the prefix */
	if (prefix > prevKey->size)
		return (EINVAL);
	d = (u_int8_t*)destKey->data;
	memcpy(d, prevKey->data, prefix);
	d += prefix;

	/* Write the suffix */
	size += suffix;
	if (size > compressed->size)
		return (EINVAL);
	memcpy(d, s, suffix);
	s += suffix;

	/* Write the data */
	size += destData->size;
	if (size > compressed->size)
		return (EINVAL);
	memcpy(destData->data, s, destData->size);
	s += destData->size;

	/* Return bytes read */
	compressed->size = (u_int32_t)(s - (u_int8_t*)compressed->data);
	return (0);
}
/* --- END verbatim copy --- */

#define COMPMAX 16
#define PREVMAX 8
#define DESTMAX 16


/*
 * Allocate a buffer of EXACTLY `n` bytes.  CBMC's malloc gives a fresh object
 * of exactly n bytes whose contents are nondeterministic, so (a) we need no
 * fill loop, and (b) any read of byte >= n -- including byte 0 of a 0-byte
 * object, the size==0 case -- is an out-of-object access CBMC reports.  We do
 * NOT return NULL for n==0: a NULL dereference is a different (modelling)
 * failure; we want the clean "read past compressed->size" over-read, so a
 * 0-size-but-valid object is the faithful model of a truncated item.
 */
static u_int8_t *exact_buf(u_int32_t n)
{
	u_int8_t *p = malloc(n);
	__CPROVER_assume(p != NULL);
	return (p);
}

void harness(void)
{
	DB db;
	DBT prevKey, prevData, compressed, destKey, destData;
	u_int32_t csize, pksize, pdsize, dkulen, ddulen;

	csize  = nondet_u32();
	pksize = nondet_u32();
	pdsize = nondet_u32();
	dkulen = nondet_u32();
	ddulen = nondet_u32();
	__CPROVER_assume(csize  <= COMPMAX);
	__CPROVER_assume(pksize <= PREVMAX);
	__CPROVER_assume(pdsize <= PREVMAX);
	__CPROVER_assume(dkulen <= DESTMAX);
	__CPROVER_assume(ddulen <= DESTMAX);

	compressed.data = exact_buf(csize);
	compressed.size = csize;
	compressed.ulen = csize;

	prevKey.data = exact_buf(pksize);
	prevKey.size = pksize;
	prevKey.ulen = pksize;

	prevData.data = exact_buf(pdsize);
	prevData.size = pdsize;
	prevData.ulen = pdsize;

	/* dest buffers are allocated at EXACTLY ulen; a write past ulen is an
	 * over-write CBMC reports. */
	destKey.data = exact_buf(dkulen);
	destKey.size = 0;
	destKey.ulen = dkulen;

	destData.data = exact_buf(ddulen);
	destData.size = 0;
	destData.ulen = ddulen;

#if defined(B1_ORIG)
	(void)b1_orig_defdecompress(&db, &prevKey, &prevData,
	    &compressed, &destKey, &destData);
#elif defined(B1_NO_WRAP_CHECK)
	(void)b1_nowrap_defdecompress(&db, &prevKey, &prevData,
	    &compressed, &destKey, &destData);
#else
	(void)__bam_defdecompress(&db, &prevKey, &prevData,
	    &compressed, &destKey, &destData);
#endif
}
