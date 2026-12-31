/*
    Copyright (c) 2016-2018 Chung, Hyung-Hwan. All rights reserved.

    Redistribution and use in source and binary forms, with or without
    modification, are permitted provided that the following conditions
    are met:
    1. Redistributions of source code must retain the above copyright
       notice, this list of conditions and the following disclaimer.
    2. Redistributions in binary form must reproduce the above copyright
       notice, this list of conditions and the following disclaimer in the
       documentation and/or other materials provided with the distribution.

    THIS SOFTWARE IS PROVIDED BY THE AUTHOR "AS IS" AND ANY EXPRESS OR
    IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES
    OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED.
    IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR ANY DIRECT, INDIRECT,
    INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT
    NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
    DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
    THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
    (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF
    THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
 */

#include "hak-prv.h"

static hak_ooi_t equalize_scale (hak_t* hak, hak_oop_t* x, hak_oop_t* y)
{
	hak_ooi_t xs, ys;
	hak_oop_t nv;
	hak_oop_t xv, yv;

	/* this function assumes that x and y are protected by the caller */

	xs = 0;
	xv = *x;
	if (HAK_IS_FPDEC(hak, xv))
	{
		xs = HAK_OOP_TO_SMOOI(((hak_oop_fpdec_t)xv)->scale);
		xv = ((hak_oop_fpdec_t)xv)->value;
	}
	else if (!hak_isint(hak, xv))
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "parameter not numeric - %O", xv);
		return -1;
	}

	ys = 0;
	yv = *y;
	if (HAK_IS_FPDEC(hak, yv))
	{
		ys = HAK_OOP_TO_SMOOI(((hak_oop_fpdec_t)yv)->scale);
		yv = ((hak_oop_fpdec_t)yv)->value;
	}
	else if (!hak_isint(hak, yv))
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "parameter not numeric - %O", yv);
		return -1;
	}

	if (xs < ys)
	{
		nv = xv;
		while (xs < ys)
		{
			/* TODO: optmize this. less multiplications */
			nv = hak_mulints(hak, nv, HAK_SMOOI_TO_OOP(10));
			if (HAK_UNLIKELY(!nv)) return -1;
			xs++;
		}

		nv = hak_makefpdec(hak, nv, xs);
		if (HAK_UNLIKELY(!nv)) return -1;

		*x = nv;
	}
	else if (xs > ys)
	{
		nv = yv;
		while (ys < xs)
		{
			nv = hak_mulints(hak, nv, HAK_SMOOI_TO_OOP(10));
			if (HAK_UNLIKELY(!nv)) return -1;
			ys++;
		}

		nv = hak_makefpdec(hak, nv, ys);
		if (HAK_UNLIKELY(!nv)) return -1;

		*y = nv;
	}

	return xs;
}

hak_oop_t hak_truncfpdecval (hak_t* hak, hak_oop_t iv, hak_ooi_t cs, hak_ooi_t ns)
{
	/* this function truncates an existing fixed-point decimal.
	 * it doesn't create a new object */

	if (cs > ns)
	{
		do
		{
			/* TODO: optimizatino... less divisions */
			iv = hak_divints(hak, iv, HAK_SMOOI_TO_OOP(10), 0, HAK_NULL);
			if (HAK_UNLIKELY(!iv)) return HAK_NULL;
			cs--;
		}
		while (cs > ns);
	}

	return iv;
}

hak_oop_t hak_addnums (hak_t* hak, hak_oop_t x, hak_oop_t y)
{
	if (!HAK_IS_FPDEC(hak, x) && !HAK_IS_FPDEC(hak, y))
	{
		/* both are probably integers */
		return hak_addints(hak, x, y);
	}
	else
	{
		hak_oop_t v;
		hak_ooi_t scale;

		hak_pushvolat(hak, &x);
		hak_pushvolat(hak, &y);

		scale = equalize_scale(hak, &x, &y);
		if (scale <= -1)
		{
			hak_popvolats(hak, 2);
			return HAK_NULL;
		}
		v = hak_addints(hak, ((hak_oop_fpdec_t)x)->value, ((hak_oop_fpdec_t)y)->value);
		hak_popvolats(hak, 2);
		if (HAK_UNLIKELY(!v)) return HAK_NULL;

		return hak_makefpdec(hak, v, scale);
	}
}

hak_oop_t hak_subnums (hak_t* hak, hak_oop_t x, hak_oop_t y)
{
	if (!HAK_IS_FPDEC(hak, x) && !HAK_IS_FPDEC(hak, y))
	{
		/* both are probably integers */
		return hak_subints(hak, x, y);
	}
	else
	{
		hak_oop_t v;
		hak_ooi_t scale;

		hak_pushvolat(hak, &x);
		hak_pushvolat(hak, &y);

		scale = equalize_scale(hak, &x, &y);
		if (scale <= -1)
		{
			hak_popvolats(hak, 2);
			return HAK_NULL;
		}
		v = hak_subints(hak, ((hak_oop_fpdec_t)x)->value, ((hak_oop_fpdec_t)y)->value);
		hak_popvolats(hak, 2);
		if (HAK_UNLIKELY(!v)) return HAK_NULL;

		return hak_makefpdec(hak, v, scale);
	}
}

static hak_oop_t mul_nums (hak_t* hak, hak_oop_t x, hak_oop_t y, int mult)
{
	hak_ooi_t xs, ys, cs, ns;
	hak_oop_t nv;
	hak_oop_t xv, yv;

	xs = 0;
	xv = x;
	if (HAK_IS_FPDEC(hak, xv))
	{
		xs = HAK_OOP_TO_SMOOI(((hak_oop_fpdec_t)xv)->scale);
		xv = ((hak_oop_fpdec_t)xv)->value;
	}
	else if (!hak_isint(hak, xv))
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "parameter not numeric - %O", xv);
		return HAK_NULL;
	}

	ys = 0;
	yv = y;
	if (HAK_IS_FPDEC(hak, y))
	{
		ys = HAK_OOP_TO_SMOOI(((hak_oop_fpdec_t)yv)->scale);
		yv = ((hak_oop_fpdec_t)yv)->value;
	}
	else if (!hak_isint(hak, yv))
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "parameter not numeric - %O", yv);
		return HAK_NULL;
	}

	nv = hak_mulints(hak, xv, yv);
	if (HAK_UNLIKELY(!nv)) return HAK_NULL;

	cs = xs + ys;
	if (cs <= 0) return nv; /* the result must be an integer */

	ns = (mult || xs > ys)? xs: ys;

	/* cs may be larger than HAK_SMOOI_MAX. but ns is guaranteed to be
	 * equal to or less than HAK_SMOOI_MAX */
	HAK_ASSERT(hak, ns <= HAK_SMOOI_MAX);

	nv = hak_truncfpdecval(hak, nv, cs, ns);
	if (HAK_UNLIKELY(!nv)) return HAK_NULL;

	return (ns <= 0)? nv: hak_makefpdec(hak, nv, ns);
}

hak_oop_t hak_mulnums (hak_t* hak, hak_oop_t x, hak_oop_t y)
{
	/* * 1.00 12.123 => 12.123, use the wider precision of the either operands */
	return mul_nums(hak, x, y, 0);
}

hak_oop_t hak_tmulnums (hak_t* hak, hak_oop_t x, hak_oop_t y)
{
	/* ~* 1.00 12.123 =>  12.12, use the precision of the first operand */
	return mul_nums(hak, x, y, 1);
}

static hak_oop_t div_nums (hak_t* hak, hak_oop_t x, hak_oop_t y, int trunc, int modulo)
{
	hak_ooi_t xs, ys, ns, i;
	hak_oop_t nv;
	hak_oop_t xv, yv;

	xs = 0;
	xv = x;
	if (HAK_IS_FPDEC(hak, xv))
	{
		xs = HAK_OOP_TO_SMOOI(((hak_oop_fpdec_t)xv)->scale);
		xv = ((hak_oop_fpdec_t)xv)->value;
	}
	else if (!hak_isint(hak, xv))
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "parameter not numeric - %O", xv);
		return HAK_NULL;
	}

	ys = 0;
	yv = y;
	if (HAK_IS_FPDEC(hak, y))
	{
		ys = HAK_OOP_TO_SMOOI(((hak_oop_fpdec_t)yv)->scale);
		yv = ((hak_oop_fpdec_t)yv)->value;
	}
	else if (!hak_isint(hak, yv))
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "parameter not numeric - %O", yv);
		return HAK_NULL;
	}

	/* unlike a sum or a product, a quotient has no scale that falls out of
	 * the operands - 1/3 does not terminate - so the scale of the result is
	 * a choice. '/' takes the wider of the two, as '*' does, and '~/' keeps
	 * the scale of the dividend.
	 *
	 * x / y is (xv / 10^xs) / (yv / 10^ys), which is xv * 10^ys / (yv * 10^xs).
	 * to hold that at scale ns, the dividend is scaled by 10^(ys + ns - xs)
	 * before the division. ns is never less than xs, so the exponent is never
	 * negative. */
	ns = (trunc || xs > ys)? xs: ys;

	nv = xv;

	hak_pushvolat(hak, &yv);
	for (i = ys + ns - xs; i > 0; i--)
	{
		nv = hak_mulints(hak, nv, HAK_SMOOI_TO_OOP(10));
		if (!nv)
		{
			hak_popvolat(hak);
			return HAK_NULL;
		}
	}

	/* no remainder is asked for, so 'modulo' only picks which way the quotient
	 * rounds - 0 truncates towards zero, 1 floors towards negative infinity.
	 * the remainder that would pair with this quotient sits at scale 'ns' and
	 * is a rounding residue, not a modulus; a fixed-point 'mdiv'/'mod' needs a
	 * separate path over equalize_scale(), where the quotient is an integer. */
	nv = hak_divints(hak, nv, yv, modulo, HAK_NULL);
	hak_popvolat(hak);
	if (!nv) return HAK_NULL;

	return hak_makefpdec(hak, nv, ns);
}

hak_oop_t hak_divnums (hak_t* hak, hak_oop_t x, hak_oop_t y, int modulo)
{
	/* / 10 4.00 => 2.50, use the wider precision of the either operands */
	return div_nums(hak, x, y, 0, modulo);
}

hak_oop_t hak_tdivnums (hak_t* hak, hak_oop_t x, hak_oop_t y, int modulo)
{
	/* ~/ 10 4.00 => 2, use the precision of the first operand */
	return div_nums(hak, x, y, 1, modulo);
}

static hak_oop_t comp_nums (hak_t* hak, hak_oop_t x, hak_oop_t y, hak_oop_t (*comper) (hak_t*, hak_oop_t, hak_oop_t))
{
	/* check both here, once. the integer and the decimal paths below caught a
	 * non-number each in its own way - "not integer" from one, "parameter not
	 * numeric" from the other, and no error at all for (= 1 "a") */
	if (!hak_isnum(hak, x) || !hak_isnum(hak, y))
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "parameter not numeric - %O", (hak_isnum(hak, x)? y: x));
		return HAK_NULL;
	}

	if (!HAK_IS_FPDEC(hak, x) && !HAK_IS_FPDEC(hak, y))
	{
		/* both are probably integers */
		return comper(hak, x, y);
	}
	else
	{
		hak_oop_t v;
		hak_ooi_t scale;

		hak_pushvolat(hak, &x);
		hak_pushvolat(hak, &y);

		scale = equalize_scale(hak, &x, &y);
		if (scale <= -1)
		{
			hak_popvolats(hak, 2);
			return HAK_NULL;
		}
		v = comper(hak, ((hak_oop_fpdec_t)x)->value, ((hak_oop_fpdec_t)y)->value);
		hak_popvolats(hak, 2);
		return v;
	}
}

hak_oop_t hak_gtnums (hak_t* hak, hak_oop_t x, hak_oop_t y)
{
	return comp_nums(hak, x, y, hak_gtints);
}

hak_oop_t hak_genums (hak_t* hak, hak_oop_t x, hak_oop_t y)
{
	return comp_nums(hak, x, y, hak_geints);
}

hak_oop_t hak_ltnums (hak_t* hak, hak_oop_t x, hak_oop_t y)
{
	return comp_nums(hak, x, y, hak_ltints);
}

hak_oop_t hak_lenums (hak_t* hak, hak_oop_t x, hak_oop_t y)
{
	return comp_nums(hak, x, y, hak_leints);
}

hak_oop_t hak_eqnums (hak_t* hak, hak_oop_t x, hak_oop_t y)
{
#if 0
	return comp_nums(hak, x, y, hak_eqints);
#else
	int n;

	/* equality never fails on a type. when either side is not a number,
	 * '=' answers what eql? answers - (= "a" "a") is true and (= 1 "a") is
	 * false. two numbers take the faster paths below and give the same
	 * answer eql? would. ordering is different: (< 1 "a") has no answer,
	 * and comp_nums() reports it.
	 *
	 * this is a primitive, not a message send. it never calls a '=' that a
	 * class redefines - hak_equalobjs() compares the class, the size and the
	 * slots. only the message form, (a = b), reaches a redefined '='. see the
	 * identity and equality notes in src/object.hak */
	if (!hak_isnum(hak, x) || !hak_isnum(hak, y))
	{
		n = hak_equalobjs(hak, x, y, HAK_EQUAL_BY_VALUE);
		if (n <= -1) return HAK_NULL;
		return n? hak->_true: hak->_false;
	}

	/* without a decimal, comp_nums() calls hak_eqints() and allocates nothing */
	if (!HAK_IS_FPDEC(hak, x) && !HAK_IS_FPDEC(hak, y)) return comp_nums(hak, x, y, hak_eqints);

	/* hak_equalnums() gives the same answer as comp_nums() for two numbers,
	 * without bringing both to one scale. comp_nums() allocates a scaled
	 * copy, one multiplication for each step of the scale difference. see
	 * hak_equalnums() below */
	n = hak_equalnums(hak, x, y);
	if (n <= -1) return HAK_NULL;
	return n? hak->_true: hak->_false;
#endif
}

hak_oop_t hak_nenums (hak_t* hak, hak_oop_t x, hak_oop_t y)
{
#if 0
	return comp_nums(hak, x, y, hak_neints);
#else
	int n;

	/* the opposite of hak_eqnums(), on the same paths. see the comments
	 * there - (~= 1 "a") is true and (~= "a" "a") is false, as nql? says */
	if (!hak_isnum(hak, x) || !hak_isnum(hak, y))
	{
		n = hak_equalobjs(hak, x, y, HAK_EQUAL_BY_VALUE);
		if (n <= -1) return HAK_NULL;
		return n? hak->_false: hak->_true;
	}
	if (!HAK_IS_FPDEC(hak, x) && !HAK_IS_FPDEC(hak, y)) return comp_nums(hak, x, y, hak_neints);

	n = hak_equalnums(hak, x, y);
	if (n <= -1) return HAK_NULL;
	return n? hak->_false: hak->_true;
#endif
}

hak_oop_t hak_sqrtnum (hak_t* hak, hak_oop_t x)
{
	if (!HAK_IS_FPDEC(hak, x))
	{
		return hak_sqrtint(hak, x);
	}
	else
	{
		hak_oop_t v;
		hak_ooi_t i, scale;

		scale = HAK_OOP_TO_SMOOI(((hak_oop_fpdec_t)x)->scale);
		v = ((hak_oop_fpdec_t)x)->value;

		/* reject a negative here rather than letting hak_sqrtint() do it. by the
		 * time the value gets there it has been scaled up by 10^scale, and the
		 * message would name that internal integer instead of the number the
		 * caller passed - (sqrt -2.25) reporting '-22500'. */
		if (HAK_OOP_IS_SMOOI(v)? (HAK_OOP_TO_SMOOI(v) < 0): HAK_IS_NBIGINT(hak, v))
		{
			hak_seterrbfmt(hak, HAK_EINVAL, "negative number - %O", x);
			return HAK_NULL;
		}

		for (i = 0; i < scale ; i++)
		{
			/* v is replaced by the result on every turn, so it needs no
			 * protection across the call. */
			v = hak_mulints(hak, v, HAK_SMOOI_TO_OOP(10));
			if (HAK_UNLIKELY(!v)) return HAK_NULL;
		}

		v = hak_sqrtint(hak, v);
		if (HAK_UNLIKELY(!v)) return HAK_NULL;

		return hak_makefpdec(hak, v, scale);
	}
}

hak_oop_t hak_absnum (hak_t* hak, hak_oop_t x)
{
	if (!HAK_IS_FPDEC(hak, x))
	{
		return hak_absint(hak, x);
	}
	else
	{
		hak_oop_t v;
		hak_ooi_t scale;

		scale = HAK_OOP_TO_SMOOI(((hak_oop_fpdec_t)x)->scale);
		v = ((hak_oop_fpdec_t)x)->value;

		v = hak_absint(hak, v);
		if (HAK_UNLIKELY(!v)) return HAK_NULL;

		return hak_makefpdec(hak, v, scale);
	}
}

/* ------------------------------------------------------------------------ *
 * EQUALITY AND HASHING BY VALUE
 *
 * a number is equal to another of the same value, whatever its class or
 * scale - 1, 1.0 and 1.00 are one key, as '=' says. the hash must agree, so
 * it cannot depend on how a value is written. a number hashes to its value
 * modulo the prime NUM_HASH_PRIME, as Python does:
 *
 *   integer v           v mod P
 *   decimal v / 10^s    v * (10^-1)^s mod P
 *
 * 1.50 is 150 * (10^-1)^2 and 1.5 is 15 * 10^-1, which are the same residue.
 * the prime keeps every hash in the small integer range, and nothing here
 * allocates an object, so a dictionary probe can call it safely.
 *
 * hak_hashobj() and hak_equalobjs() in obj.c call hak_hashnum() and
 * hak_equalnums() for a number. hak_eqnums() above is the '=' operator. it
 * answers true or false as an object, and it may allocate.
 * ------------------------------------------------------------------------ */

/* the largest prime that does not exceed HAK_SMOOI_MAX, with HAK_OOP_TAG_BITS_LO
 * at 2. HAK_SMOOI_MAX is the Mersenne prime 2^61-1 for a 64-bit word and 8191
 * for a 16-bit word. 2^29-1 is not a prime, so a 32-bit word takes 2^29-3. */
#if (HAK_SIZEOF_OOW_T == 4)
#	define NUM_HASH_PRIME ((hak_oow_t)HAK_SMOOI_MAX - 2)
#else
#	define NUM_HASH_PRIME ((hak_oow_t)HAK_SMOOI_MAX)
#endif

/* a + b mod P, for a and b below P. P is below half the word range, so the
 * sum cannot overflow */
static HAK_INLINE hak_oow_t num_hash_add (hak_oow_t a, hak_oow_t b)
{
	a += b;
	return (a >= NUM_HASH_PRIME)? (a - NUM_HASH_PRIME): a;
}

/* a * b mod P, for a and b below P, by doubling and adding. it needs no type
 * wider than a word, which a pre-C99 compiler may not have */
static hak_oow_t num_hash_mul (hak_oow_t a, hak_oow_t b)
{
	hak_oow_t r = 0;
	while (b > 0)
	{
		if (b & 1) r = num_hash_add(r, a);
		a = num_hash_add(a, a);
		b >>= 1;
	}
	return r;
}

/* 10^-1 mod P. with P = 10q + r, k * P + 1 is a multiple of 10 for one k in
 * 1..9, and the inverse is (k * P + 1) / 10 = k * q + (k * r + 1) / 10, which
 * cannot overflow */
static hak_oow_t num_hash_inv10 (void)
{
	hak_oow_t q = NUM_HASH_PRIME / 10, r = NUM_HASH_PRIME % 10, k;
	for (k = 1; (k * r + 1) % 10 != 0; k++) /* nothing */;
	return k * q + (k * r + 1) / 10;
}

/* (10^-1)^scale mod P */
static hak_oow_t num_hash_scale (hak_oow_t scale)
{
	hak_oow_t r = 1, b = num_hash_inv10();
	while (scale > 0)
	{
		if (scale & 1) r = num_hash_mul(r, b);
		b = num_hash_mul(b, b);
		scale >>= 1;
	}
	return r;
}

/* the hash of an integer, a small one or a big one */
static hak_oow_t num_hash_int (hak_t* hak, hak_oop_t v)
{
	hak_oow_t h;
	int neg;

	if (HAK_OOP_IS_SMOOI(v))
	{
		hak_ooi_t n = HAK_OOP_TO_SMOOI(v);
		neg = (n < 0);
		h = (neg? -(hak_oow_t)n: (hak_oow_t)n) % NUM_HASH_PRIME;
	}
	else
	{
		hak_oow_t i, j;

		HAK_ASSERT(hak, HAK_IS_BIGINT(hak, v));
		neg = HAK_IS_NBIGINT(hak, v);

		/* Horner's rule from the most significant word. the sign is in the
		 * class, not in the words */
		h = 0;
		for (i = HAK_OBJ_GET_SIZE(v); i > 0; )
		{
			i--;
			for (j = 0; j < HAK_LIW_BITS; j++) h = num_hash_add(h, h);
			h = num_hash_add(h, (hak_oow_t)HAK_OBJ_GET_LIWORD_VAL(v, i) % NUM_HASH_PRIME);
		}
	}

	return (neg && h > 0)? (NUM_HASH_PRIME - h): h;
}

/* the hash of a number - see the comment at the top of this section */
hak_oow_t hak_hashnum (hak_t* hak, hak_oop_t v)
{
	if (HAK_IS_FPDEC(hak, v))
	{
		hak_oop_fpdec_t f = (hak_oop_fpdec_t)v;
		HAK_ASSERT(hak, HAK_OOP_IS_SMOOI(f->scale) && HAK_OOP_TO_SMOOI(f->scale) > 0);
		return num_hash_mul(num_hash_int(hak, f->value), num_hash_scale((hak_oow_t)HAK_OOP_TO_SMOOI(f->scale)));
	}
	return num_hash_int(hak, v);
}

/* the magnitude(unsigned absolute value) of an integer as large integer words,
 * least significant first, without leading zero words. a small integer goes
 * into buf, which must hold a word. zero has no words. */
static const hak_liw_t* num_magnitude (hak_t* hak, hak_oop_t v, hak_liw_t* buf, hak_oow_t* len, int* neg)
{
	const hak_liw_t* p;
	hak_oow_t n;

	if (HAK_OOP_IS_SMOOI(v))
	{
		hak_ooi_t iv = HAK_OOP_TO_SMOOI(v);
		hak_oow_t w = (iv < 0)? -(hak_oow_t)iv: (hak_oow_t)iv;

		*neg = (iv < 0);
	#if (HAK_LIW_BITS == HAK_OOW_BITS)
		buf[0] = w;
		n = 1;
	#else
		buf[0] = (hak_liw_t)w;
		buf[1] = (hak_liw_t)(w >> HAK_LIW_BITS);
		n = 2;
	#endif
		p = buf;
	}
	else
	{
		HAK_ASSERT(hak, HAK_IS_BIGINT(hak, v));
		*neg = HAK_IS_NBIGINT(hak, v);
		n = HAK_OBJ_GET_SIZE(v);
		p = ((hak_oop_liword_t)v)->slot;
	}

	while (n > 0 && p[n - 1] == 0) n--;
	*len = n;
	return p;
}

/* x == y by value for two numbers, integers or decimals in any mix. 1.5 and
 * 1.50 are equal, and so are 2 and 2.0. the one with the larger scale is divided by
 * 10 for each step of the difference, in a buffer of words rather than an
 * object, and the two magnitudes are compared. a remainder on the way means
 * the two differ. -1 if the buffer cannot be allocated. */
int hak_equalnums (hak_t* hak, hak_oop_t x, hak_oop_t y)
{
	hak_oop_t xv, yv, t;
	hak_oow_t xs, ys, d, xl, yl, i;
	hak_liw_t xbuf[2], ybuf[2], lbuf[16];
	const hak_liw_t* xp, * yp;
	hak_liw_t* w;
	int xneg, yneg, n;

	if (HAK_IS_FPDEC(hak, x))
	{
		xv = ((hak_oop_fpdec_t)x)->value;
		xs = (hak_oow_t)HAK_OOP_TO_SMOOI(((hak_oop_fpdec_t)x)->scale);
	}
	else
	{
		xv = x;
		xs = 0;
	}

	if (HAK_IS_FPDEC(hak, y))
	{
		yv = ((hak_oop_fpdec_t)y)->value;
		ys = (hak_oow_t)HAK_OOP_TO_SMOOI(((hak_oop_fpdec_t)y)->scale);
	}
	else
	{
		yv = y;
		ys = 0;
	}

	/* let y be the one with the larger scale */
	if (xs > ys)
	{
		t = xv;
		xv = yv;
		yv = t;
		d = xs;
		xs = ys;
		ys = d;
	}
	d = ys - xs;

	HAK_ASSERT(hak, hak_isnum(hak, x) && hak_isnum(hak, y));

	xp = num_magnitude(hak, xv, xbuf, &xl, &xneg);
	yp = num_magnitude(hak, yv, ybuf, &yl, &yneg);

	/* zero has no sign, so it is compared before the signs. one length is 0
	 * here, so equal lengths mean both values are zero */
	if (xl == 0 || yl == 0) return xl == yl; /* both are zeros */
	if (xneg != yneg) return 0;

	if (d == 0)
	{
		/* the same scale - the same magnitude or not */
		return (xl == yl && HAK_MEMCMP(xp, yp, xl * HAK_SIZEOF(hak_liw_t)) == 0);
	}

	/* dividing only makes y smaller. it cannot come down to x if it starts
	 * with fewer words */
	if (yl < xl) return 0;

	if (yl <= HAK_COUNTOF(lbuf)) w = lbuf;
	else
	{
		w = (hak_liw_t*)hak_allocmem(hak, yl * HAK_SIZEOF(hak_liw_t));
		if (HAK_UNLIKELY(!w)) return -1;
	}
	HAK_MEMCPY(w, yp, yl * HAK_SIZEOF(hak_liw_t));

	/* y is not zero, so it runs out of trailing zeros, and a remainder ends
	 * the loop long before d does if d is large */
	n = 1;
	while (d > 0)
	{
		hak_lidw_t rem = 0;

		for (i = yl; i > 0; )
		{
			hak_lidw_t t2;
			i--;
			t2 = (rem << HAK_LIW_BITS) | w[i];
			w[i] = (hak_liw_t)(t2 / 10);
			rem = t2 % 10;
		}
		if (rem != 0) { n = 0; break; }

		while (yl > 0 && w[yl - 1] == 0) yl--;
		if (yl < xl) { n = 0; break; }
		d--;
	}

	if (n) n = (xl == yl && HAK_MEMCMP(xp, w, xl * HAK_SIZEOF(hak_liw_t)) == 0);

	if (w != lbuf) hak_freemem(hak, w);
	return n;
}
