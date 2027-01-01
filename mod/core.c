/*
 * $Id$
 *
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


#include "_core.h"
#if defined(__VMS)
#include "[-.lib]hak-prv.h"
#else
#include "../lib/hak-prv.h"
#endif

static hak_pfrc_t pf_core_basic_new (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t obj, inst;
	hak_ooi_t nsize;

	obj = HAK_STACK_GETARG(hak, nargs, 0);
	if (!HAK_IS_CLASS(hak, obj))
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "object not class - %O", obj);
		return HAK_PF_FAILURE;
	}

	nsize = 0;
	if (nargs >= 2)
	{
		hak_oop_t size;

		size = HAK_STACK_GETARG(hak, nargs, 1);
		if (!HAK_OOP_IS_SMOOI(size))
		{
			hak_seterrbfmt(hak, HAK_EINVAL, "size not numeric - %O", size);
			return HAK_PF_FAILURE;
		}

		nsize = HAK_OOP_TO_SMOOI(size);
		if (nsize < 0)
		{
			hak_seterrbfmt(hak, HAK_EINVAL, "size not valid - %zd", nsize);
			return HAK_PF_FAILURE;
		}
	}

	inst = hak_instantiate(hak, (hak_oop_class_t)obj, HAK_NULL, nsize);
	if (HAK_UNLIKELY(!inst)) return HAK_PF_FAILURE;

	HAK_STACK_SETRET(hak, nargs, inst);
	return HAK_PF_SUCCESS;
}

static hak_pfrc_t __basic_at (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs, int span_fixed)
{
	hak_oop_t obj, val;
	hak_oop_t pos;
	hak_oow_t index;
	hak_oop_class_t _class;

	obj = HAK_STACK_GETARG(hak, nargs, 0);
	pos = HAK_STACK_GETARG(hak, nargs, 1);

	if (!HAK_OOP_IS_POINTER(obj) || !HAK_OBJ_GET_FLAGS_FLEXI(obj))
	{
	unindexable:
		/* the receiver is a special numeric object or a non-indexable object */
		hak_seterrbfmt(hak, HAK_EINVAL, "receiver not indexable - %O", obj);
		return HAK_PF_FAILURE;
	}

	if (hak_inttooow_noseterr(hak, pos, &index) <= 0)
	{
		/* negative integer or not integer */
		hak_seterrbfmt(hak, HAK_EINVAL, "position not valid - %O", pos);
		return HAK_PF_FAILURE;
	}

	_class = (hak_oop_class_t)HAK_CLASSOF(hak, obj);

	if (span_fixed)
	{
		hak_oow_t size;
		size = HAK_OBJ_GET_SIZE(obj);
		if (index >= size)
		{
			hak_seterrbfmt(hak, HAK_EINVAL, "position(%zd) out of range - negative or greater than or equal to %zu", index, (hak_ooi_t)size);
			return HAK_PF_FAILURE;
		}
	}
	else
	{
		hak_oow_t fixed, flexi;

		fixed = HAK_CLASS_SPEC_NAMED_INSTVARS(HAK_OOP_TO_SMOOI(_class->spec));
		flexi = HAK_OBJ_GET_SIZE(obj) - fixed;
		if (index >= flexi)
		{
			hak_seterrbfmt(hak, HAK_EINVAL, "position(%zd) out of range - negative or greater than or equal to %zu", index, (hak_ooi_t)flexi);
			return HAK_PF_FAILURE;
		}
		index += fixed;
	}

	switch (HAK_OBJ_GET_FLAGS_TYPE(obj))
	{
		case HAK_OBJ_TYPE_OOP:
			val = HAK_OBJ_GET_OOP_VAL(obj, index);
			break;

		case HAK_OBJ_TYPE_CHAR:
		{
			hak_ooch_t c;
			c = HAK_OBJ_GET_CHAR_VAL(obj, index);
			val = HAK_CHAR_TO_OOP(c);
			break;
		}

		case HAK_OBJ_TYPE_BYTE:
		{
			hak_ooi_t b;
			b = HAK_OBJ_GET_BYTE_VAL(obj, index);
			val = HAK_SMOOI_TO_OOP(b);
			break;
		}

		case HAK_OBJ_TYPE_HALFWORD:
			val = hak_oowtoint(hak, HAK_OBJ_GET_HALFWORD_VAL(obj, index));
			if (HAK_UNLIKELY(!val)) return HAK_PF_FAILURE;
			break;

		case HAK_OBJ_TYPE_WORD:
			val = hak_oowtoint(hak, HAK_OBJ_GET_WORD_VAL(obj, index));
			if (HAK_UNLIKELY(!val)) return HAK_PF_FAILURE;
			break;

		default:
			goto unindexable;
	}


	HAK_STACK_SETRET(hak, nargs, val);
	return HAK_PF_SUCCESS;
}

static hak_pfrc_t pf_core_basic_at (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	return __basic_at(hak, mod, nargs, 0);
}

static hak_pfrc_t pf_core_prim_at (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	return __basic_at(hak, mod, nargs, 1);
}

static hak_pfrc_t __basic_at_put (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs, int span_fixed)
{
	hak_oop_t obj, val;
	hak_oop_t pos;
	hak_oow_t index;
	hak_oop_class_t _class;

	obj = HAK_STACK_GETARG(hak, nargs, 0);
	pos = HAK_STACK_GETARG(hak, nargs, 1);
	val = HAK_STACK_GETARG(hak, nargs, 2);

	if (!HAK_OOP_IS_POINTER(obj) || !HAK_OBJ_GET_FLAGS_FLEXI(obj))
	{
	unindexable:
		hak_seterrbfmt(hak, HAK_EINVAL, "receiver not indexable - %O", obj);
		return HAK_PF_FAILURE;
	}

	if (HAK_OBJ_GET_FLAGS_RDONLY(obj))
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "receiver immutable - %O", obj);
		return HAK_PF_FAILURE;
	}

	if (hak_inttooow_noseterr(hak, pos, &index) <= 0)
	{
		/* negative integer or not integer */
		hak_seterrbfmt(hak, HAK_EINVAL, "position not valid - %O", pos);
		return HAK_PF_FAILURE;
	}

	_class = (hak_oop_class_t)HAK_CLASSOF(hak, obj);
	if (span_fixed) /* include the fixed part in positioning */
	{
		hak_oow_t size;

		size = HAK_OBJ_GET_SIZE(obj);
		if (index >= size)
		{
			hak_seterrbfmt(hak, HAK_EINVAL, "position(%zd) out of range - negative or greater than or equal to %zu", index, (hak_ooi_t)size);
			return HAK_PF_FAILURE;
		}
	}
	else
	{
		hak_oow_t fixed, flexi;

		fixed = HAK_CLASS_SPEC_NAMED_INSTVARS(HAK_OOP_TO_SMOOI(_class->spec));
		flexi = HAK_OBJ_GET_SIZE(obj) - fixed;
		if (index >= flexi)
		{
			hak_seterrbfmt(hak, HAK_EINVAL, "position(%zd) out of range - negative or greater than or equal to %zu", index, (hak_ooi_t)HAK_OBJ_GET_SIZE(obj));
			return HAK_PF_FAILURE;
		}
		index += fixed;
	}

	switch (HAK_OBJ_GET_FLAGS_TYPE(obj))
	{
		case HAK_OBJ_TYPE_OOP:
			HAK_OBJ_SET_OOP_VAL(obj, index, val);
			break;

		case HAK_OBJ_TYPE_CHAR:
		{
			hak_ooch_t c;
			if (!HAK_OOP_IS_CHAR(val))
			{
				hak_seterrbfmt(hak, HAK_EINVAL, "value not character - %O", val);
				return HAK_PF_FAILURE;
			}
			c = HAK_OOP_TO_CHAR(val);
			HAK_OBJ_SET_CHAR_VAL(obj, index, c);
			break;
		}

		case HAK_OBJ_TYPE_BYTE:
		{
			hak_ooi_t b;
			if (!HAK_OOP_IS_SMOOI(val))
			{
				hak_seterrbfmt(hak, HAK_EINVAL, "value not byte - %O", val);
				return HAK_PF_FAILURE;
			}
			b = HAK_OOP_TO_SMOOI(val);
			HAK_OBJ_SET_BYTE_VAL(obj, index, b);
			break;
		}

		case HAK_OBJ_TYPE_HALFWORD:
		{
			hak_oow_t w;
			if (hak_inttooow(hak, val, &w) <= -1) return HAK_PF_FAILURE;
			HAK_OBJ_SET_HALFWORD_VAL(obj, index, w);
			break;
		}

		case HAK_OBJ_TYPE_WORD:
		{
			hak_oow_t w;
			if (hak_inttooow(hak, val, &w) <= -1) return HAK_PF_FAILURE;
			HAK_OBJ_SET_WORD_VAL(obj, index, w);
			break;
		}

		default:
			goto unindexable;
	}


	HAK_STACK_SETRET(hak, nargs, val);
	return HAK_PF_SUCCESS;
}

static hak_pfrc_t pf_core_basic_at_put (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	return __basic_at_put(hak, mod, nargs, 0);
}

static hak_pfrc_t pf_core_prim_at_put (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	return __basic_at_put(hak, mod, nargs, 1);
}

static hak_pfrc_t pf_core_basic_size (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_oop_t src;
	hak_oop_t size;

	src = (hak_oop_oop_t)HAK_STACK_GETARG(hak, nargs, 0);

	if (!HAK_OOP_IS_POINTER(src))
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "source not sizable - %O", src);
		return HAK_PF_FAILURE;
	}

	size = hak_oowtoint(hak, HAK_OBJ_GET_SIZE(src));
	if (!size) return HAK_PF_FAILURE;

	HAK_STACK_SETRET(hak, nargs, size);
	return HAK_PF_SUCCESS;
}

/* ------------------------------------------------------------------------ *
 * CONS CELLS
 *
 * A data list written #(1 2 3) is a chain of Cons cells, and a Cons keeps its
 * head and tail in named instance variables rather than indexed slots. That
 * puts it outside the reach of basicAt and primAt, both of which require a
 * flexi (indexed) receiver, so a list was previously opaque to hak code. These
 * three give the class library what it needs to walk one and to build one.
 * ------------------------------------------------------------------------ */

static hak_pfrc_t pf_core_car (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t obj;

	obj = HAK_STACK_GETARG(hak, nargs, 0);
	if (!HAK_IS_CONS(hak, obj))
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "receiver not a cons - %O", obj);
		return HAK_PF_FAILURE;
	}

	HAK_STACK_SETRET(hak, nargs, HAK_CONS_CAR(obj));
	return HAK_PF_SUCCESS;
}

static hak_pfrc_t pf_core_cdr (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t obj;

	obj = HAK_STACK_GETARG(hak, nargs, 0);
	if (!HAK_IS_CONS(hak, obj))
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "receiver not a cons - %O", obj);
		return HAK_PF_FAILURE;
	}

	HAK_STACK_SETRET(hak, nargs, HAK_CONS_CDR(obj));
	return HAK_PF_SUCCESS;
}

/* (core.cons head tail) -> a new cons cell */
static hak_pfrc_t pf_core_cons (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t car, cdr, c;

	car = HAK_STACK_GETARG(hak, nargs, 0);
	cdr = HAK_STACK_GETARG(hak, nargs, 1);

	/* keep both rooted across the allocation. the argument stack roots them
	 * too and the collector is mark-sweep, so this is belt-and-braces; it is
	 * what would keep these local copies valid if the compacting collector in
	 * gc.c were ever turned on. */
	hak_pushvolat(hak, &car);
	hak_pushvolat(hak, &cdr);
	c = hak_makecons(hak, car, cdr);
	hak_popvolats(hak, 2);
	if (HAK_UNLIKELY(!c)) return HAK_PF_FAILURE;

	HAK_STACK_SETRET(hak, nargs, c);
	return HAK_PF_SUCCESS;
}

/* (core.classOf obj) -> the class of obj
 *
 * className answers a string, which is no use for building something of the
 * same kind as the receiver. This answers the class itself, so that a method
 * can do what Smalltalk spells "self species new:" - collect and select on a
 * String returning a String rather than an Array of characters.
 *
 * HAK_CLASSOF() copes with a value encoded into the pointer - a small integer,
 * a character, an error or a small pointer - so this is total: every object has
 * a class.
 */
static hak_pfrc_t pf_core_class_of (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t obj;
	obj = HAK_STACK_GETARG(hak, nargs, 0);
	HAK_STACK_SETRET(hak, nargs, (hak_oop_t)HAK_CLASSOF(hak, obj));
	return HAK_PF_SUCCESS;
}

static hak_pfrc_t pf_core_class_name (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t obj;

	obj = HAK_STACK_GETARG(hak, nargs, 0);

	if (!HAK_IS_CLASS(hak, obj))
	{
	#if 0
		hak_seterrbfmt(hak, HAK_EINVAL, "receiver not class - %O", obj);
		return HAK_PF_FAILURE;
	#else
		obj = (hak_oop_t)HAK_CLASSOF(hak, obj);
		HAK_ASSERT (hak, HAK_IS_CLASS(hak, obj));
	#endif
	}

	HAK_STACK_SETRET(hak, nargs, ((hak_oop_class_t)obj)->name);
	return HAK_PF_SUCCESS;
}

static hak_pfrc_t pf_core_class_superclass (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t obj;

	obj = HAK_STACK_GETARG(hak, nargs, 0);

	if (!HAK_IS_CLASS(hak, obj))
	{
	#if 0
		hak_seterrbfmt(hak, HAK_EINVAL, "receiver not class - %O", obj);
		return HAK_PF_FAILURE;
	#else
		obj = (hak_oop_t)HAK_CLASSOF(hak, obj);
		HAK_ASSERT (hak, HAK_IS_CLASS(hak, obj));
	#endif
	}

	HAK_STACK_SETRET(hak, nargs, ((hak_oop_class_t)obj)->superclass);
	return HAK_PF_SUCCESS;
}

static hak_pfrc_t pf_core_class_responds_to (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t obj;
	hak_oop_t msg;
	int x;

	obj = HAK_STACK_GETARG(hak, nargs, 0);
	msg = HAK_STACK_GETARG(hak, nargs, 1);
	if (!HAK_IS_CLASS(hak, obj))
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "receiver not class - %O", msg);
		return HAK_PF_FAILURE;
	}
	if (!HAK_OBJ_IS_CHAR_POINTER(msg))
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "invalid message - %O", msg);
		return HAK_PF_FAILURE;
	}

	x = hak_class_responds_to(hak, obj, msg);
	HAK_STACK_SETRET(hak, nargs, (x? hak->_true: hak->_false));
	return HAK_PF_SUCCESS;
}

static hak_pfrc_t pf_core_inst_responds_to (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t obj;
	hak_oop_t msg;
	int x;

	obj = HAK_STACK_GETARG(hak, nargs, 0);
	msg = HAK_STACK_GETARG(hak, nargs, 1);
	if (!HAK_OBJ_IS_CHAR_POINTER(msg))
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "invalid message - %O", msg);
		return HAK_PF_FAILURE;
	}

	x = hak_inst_responds_to(hak, obj, msg);
	HAK_STACK_SETRET(hak, nargs, (x? hak->_true: hak->_false));
	return HAK_PF_SUCCESS;
}

/* ------------------------------------------------------------------------ *
 * CHARACTER ENCODING
 *
 * The bridge between a byte stream and a text stream. Both directions take an
 * explicit range so a caller can work straight out of its own buffer, and the
 * codec is named per call rather than taken from the vm, so two streams may
 * read two different encodings at once.
 * ------------------------------------------------------------------------ */

/* the codec named by an optional argument, or the vm's own when it is absent */
static hak_cmgr_t* get_cmgr_arg (hak_t* hak, hak_ooi_t nargs, hak_ooi_t argidx)
{
	hak_oop_t t;
	const hak_ooch_t* p;
	hak_oow_t len;

	if (nargs <= argidx) return HAK_CMGR(hak);

	t = HAK_STACK_GETARG(hak, nargs, argidx);
	if (t == hak->_nil) return HAK_CMGR(hak);

	if (!HAK_OBJ_IS_CHAR_POINTER(t))
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "codec not a string - %O", t);
		return HAK_NULL;
	}

	p = HAK_OBJ_GET_CHAR_SLOT(t);
	len = HAK_OBJ_GET_SIZE(t);

	/* compared here rather than through hak_get_cmgr_by_name() so that no
	 * conversion of the name itself is needed - which would be circular. */
	if ((len == 4 && p[0] == 'u' && p[1] == 't' && p[2] == 'f' && p[3] == '8') ||
	    (len == 5 && p[0] == 'u' && p[1] == 't' && p[2] == 'f' && p[3] == '-' && p[4] == '8'))
		return hak_get_cmgr_by_id(HAK_CMGR_UTF8);
	if ((len == 5 && p[0] == 'u' && p[1] == 't' && p[2] == 'f' && p[3] == '1' && p[4] == '6') ||
	    (len == 6 && p[0] == 'u' && p[1] == 't' && p[2] == 'f' && p[3] == '-' && p[4] == '1' && p[5] == '6'))
		return hak_get_cmgr_by_id(HAK_CMGR_UTF16);
	if (len == 3 && p[0] == 'm' && p[1] == 'b' && p[2] == '8')
		return hak_get_cmgr_by_id(HAK_CMGR_MB8);

	hak_seterrbfmt(hak, HAK_EINVAL, "unknown codec - %O", t);
	return HAK_NULL;
}

/* the byte range an argument triple(object, offset, length) names, clamped to the object. */
static int get_range_args (hak_t* hak, hak_ooi_t nargs, hak_oop_t obj, hak_ooi_t* offp, hak_ooi_t* lenp)
{
	hak_oop_t a;
	hak_ooi_t size, off = 0, len;

	size = HAK_OBJ_GET_SIZE(obj);
	len = size;

	if (nargs >= 2)
	{
		a = HAK_STACK_GETARG(hak, nargs, 1);
		if (!HAK_OOP_IS_SMOOI(a))
		{
			hak_seterrbfmt(hak, HAK_EINVAL, "offset not numeric - %O", a);
			return -1;
		}
		off = HAK_OOP_TO_SMOOI(a);
		if (off < 0) off = 0;
		else if (off > size) off = size;
		len = size - off;

		if (nargs >= 3)
		{
			a = HAK_STACK_GETARG(hak, nargs, 2);
			if (!HAK_OOP_IS_SMOOI(a))
			{
				hak_seterrbfmt(hak, HAK_EINVAL, "length not numeric - %O", a);
				return -1;
			}
			if (HAK_OOP_TO_SMOOI(a) < len) len = HAK_OOP_TO_SMOOI(a);
			if (len < 0) len = 0;
		}
	}

	*offp = off;
	*lenp = len;
	return 0;
}

/* (core.decode-chars bytes [offset [length [codec]]]) -> #[String consumed]
 *
 * Decodes as many COMPLETE characters as the range holds and answers both the
 * string and the number of bytes that went into it. A partial character at
 * the end stops the decoding instead of failing it, which is what lets a
 * reader decode straight out of its own input buffer and leave the tail there
 * for the next refill - so no decoder state need be kept anywhere. An illegal
 * byte, as opposed to a truncated one, is an error.
 */
static hak_pfrc_t pf_core_decode_chars (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t src, str, arr;
	hak_ooi_t off, len;
	hak_cmgr_t* cmgr;
	hak_oow_t bcslen, oocslen;

	src = HAK_STACK_GETARG(hak, nargs, 0);
	if (!HAK_OBJ_IS_BYTE_POINTER(src))
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "source not a byte array - %O", src);
		return HAK_PF_FAILURE;
	}

	if (get_range_args(hak, nargs, src, &off, &len) <= -1) return HAK_PF_FAILURE; /* invalid arguments */

	cmgr = get_cmgr_arg(hak, nargs, 3);
	if (!cmgr) return HAK_PF_FAILURE; /* unknown codec */

#if defined(HAK_OOCH_IS_BCH)
	/* a character IS a byte in this build, so there is nothing to decode and
	 * the codec cannot come into it */
	bcslen = len;
	oocslen = len;
#else
	{
		int n;
		bcslen = len;
		oocslen = 0;
		/* a first pass for the count. 'all' is 0, so a truncated character at
		 * the end simply ends the conversion and bcslen reports where. */
		n = hak_conv_bchars_to_uchars_with_cmgr(
			(const hak_bch_t*)&HAK_OBJ_GET_BYTE_SLOT(src)[off], &bcslen, HAK_NULL, &oocslen, cmgr, 0);
		if (n <= -1 && n != -2 && n != -3)
		{
			hak_seterrbfmt(hak, HAK_EECERR, "undecodable byte in the source");
			return HAK_PF_FAILURE;
		}
	}
#endif

	str = hak_instantiate(hak, hak->c_string, HAK_NULL, oocslen);
	if (HAK_UNLIKELY(!str)) return HAK_PF_FAILURE;

	if (oocslen > 0)
	{
#if defined(HAK_OOCH_IS_BCH)
		HAK_MEMCPY(HAK_OBJ_GET_CHAR_SLOT(str), &HAK_OBJ_GET_BYTE_SLOT(src)[off], oocslen);
#else
		hak_oow_t b2 = bcslen, o2 = oocslen;
		hak_pushvolat(hak, &str);
		hak_conv_bchars_to_uchars_with_cmgr(
			(const hak_bch_t*)&HAK_OBJ_GET_BYTE_SLOT(src)[off], &b2,
			HAK_OBJ_GET_CHAR_SLOT(str), &o2, cmgr, 0);
		hak_popvolat(hak);
#endif
	}

	hak_pushvolat(hak, &str);
	arr = hak_makearray(hak, 2);
	hak_popvolat(hak);
	if (HAK_UNLIKELY(!arr)) return HAK_PF_FAILURE;

	HAK_OBJ_SET_OOP_VAL(arr, 0, str);
	HAK_OBJ_SET_OOP_VAL(arr, 1, HAK_SMOOI_TO_OOP((hak_ooi_t)bcslen));

	HAK_STACK_SETRET(hak, nargs, arr);
	return HAK_PF_SUCCESS;
}

/* (core.encode-chars string [offset [length [codec]]]) -> ByteArray
 *
 * The other direction. Encoding cannot be truncated the way decoding can -
 * a whole string is always representable - so this answers the bytes alone.
 */
static hak_pfrc_t pf_core_encode_chars (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t src, ba;
	hak_ooi_t off, len;
	hak_cmgr_t* cmgr;
	hak_oow_t oocslen, bcslen;

	src = HAK_STACK_GETARG(hak, nargs, 0);
	if (!HAK_OBJ_IS_CHAR_POINTER(src))
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "source not a string - %O", src);
		return HAK_PF_FAILURE;
	}

	if (get_range_args(hak, nargs, src, &off, &len) <= -1) return HAK_PF_FAILURE; /* invalid arguments */

	cmgr = get_cmgr_arg(hak, nargs, 3);
	if (!cmgr) return HAK_PF_FAILURE; /* unknown codec */

#if defined(HAK_OOCH_IS_BCH)
	oocslen = len;
	bcslen = len;
#else
	{
		int n;
		oocslen = len;
		bcslen = 0;
		n = hak_conv_uchars_to_bchars_with_cmgr(
			&HAK_OBJ_GET_CHAR_SLOT(src)[off], &oocslen, HAK_NULL, &bcslen, cmgr);
		if (n <= -1 && n != -2)
		{
			hak_seterrbfmt(hak, HAK_EECERR, "unencodable character in the source");
			return HAK_PF_FAILURE;
		}
	}
#endif

	ba = hak_instantiate(hak, hak->c_byte_array, HAK_NULL, bcslen);
	if (HAK_UNLIKELY(!ba)) return HAK_PF_FAILURE;

	if (bcslen > 0)
	{
#if defined(HAK_OOCH_IS_BCH)
		HAK_MEMCPY(HAK_OBJ_GET_BYTE_SLOT(ba), &HAK_OBJ_GET_CHAR_SLOT(src)[off], bcslen);
#else
		hak_oow_t o2 = (hak_oow_t)len, b2 = bcslen;
		hak_conv_uchars_to_bchars_with_cmgr(
			&HAK_OBJ_GET_CHAR_SLOT(src)[off], &o2,
			(hak_bch_t*)HAK_OBJ_GET_BYTE_SLOT(ba), &b2, cmgr);
#endif
	}

	HAK_STACK_SETRET(hak, nargs, ba);
	return HAK_PF_SUCCESS;
}

static hak_pfrc_t pf_core_slice (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t src, slice, a1, a2;
	hak_ooi_t size;
	hak_ooi_t pos;
	hak_ooi_t len;
	hak_ooi_t i;

	src = HAK_STACK_GETARG(hak, nargs, 0);
	a1 = HAK_STACK_GETARG(hak, nargs, 1);
	a2 = HAK_STACK_GETARG(hak, nargs, 2);

	if (!HAK_OOP_IS_POINTER(src))
	{
	unsliceable:
		hak_seterrbfmt(hak, HAK_EINVAL, "source not sliceable - %O", src);
		return HAK_PF_FAILURE;
	}

	if (!HAK_OOP_IS_SMOOI(a1))
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "position not numeric - %O", a1);
		return HAK_PF_FAILURE;
	}
	if (!HAK_OOP_IS_SMOOI(a2))
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "length not numeric - %O", a2);
		return HAK_PF_FAILURE;
	}

	size = HAK_OBJ_GET_SIZE(src);
	pos = HAK_OOP_TO_SMOOI(a1);
	len = HAK_OOP_TO_SMOOI(a2);

	if (pos < 0) pos = 0;
	else if (pos >= size) pos = size;
	if (len >= size - pos) len = size - pos;
	/* a length of its own can still be negative, and hak_instantiate() takes
	 * an unsigned count - an unclamped -1 arrives there as 2^64-1 and comes
	 * back as a complaint about flexi-fields rather than about the argument.
	 * get_range_args() clamps the same way for decode-chars/encode-chars. */
	if (len < 0) len = 0;

/* TODO: check if the object is an indexable object from the class spec... */
	/* use HAK_OBJ_GET_CLASS() instead of HAK_CLASSOF() as we know it's an object */
	slice = hak_instantiate(hak, (hak_oop_class_t)HAK_OBJ_GET_CLASS(src), HAK_NULL, len);
	if (HAK_UNLIKELY(!slice)) return HAK_PF_FAILURE;

/* OR if add by the number of fixed fields??? */
	switch (HAK_OBJ_GET_FLAGS_TYPE(src))
	{
		case HAK_OBJ_TYPE_OOP:
			for (i = 0; i < len; i++) HAK_OBJ_GET_OOP_VAL(slice, i) = HAK_OBJ_GET_OOP_VAL(src, pos + i);
			break;

		case HAK_OBJ_TYPE_CHAR:
			for (i = 0; i < len; i++) HAK_OBJ_GET_CHAR_VAL(slice, i) = HAK_OBJ_GET_CHAR_VAL(src, pos + i);
			break;

		case HAK_OBJ_TYPE_BYTE:
			for (i = 0; i < len; i++) HAK_OBJ_GET_BYTE_VAL(slice, i) = HAK_OBJ_GET_BYTE_VAL(src, pos + i);
			break;

		case HAK_OBJ_TYPE_HALFWORD:
			for (i = 0; i < len; i++) HAK_OBJ_GET_HALFWORD_VAL(slice, i) = HAK_OBJ_GET_HALFWORD_VAL(src, pos + i);
			break;

		case HAK_OBJ_TYPE_WORD:
			for (i = 0; i < len; i++) HAK_OBJ_GET_WORD_VAL(slice, i) = HAK_OBJ_GET_WORD_VAL(src, pos + i);
			break;

		default:
			goto unsliceable;
	}

	HAK_STACK_SETRET(hak, nargs, slice);
	return HAK_PF_SUCCESS;
}

static hak_pfrc_t pf_core_char_to_smooi (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t rcv, out;
	hak_ooi_t code;

	rcv = HAK_STACK_GETARG(hak, nargs, 0);
	if (!HAK_OOP_IS_CHAR(rcv))
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "receiver not Character - %O", rcv);
		return HAK_PF_FAILURE;
	}

	code = HAK_OOP_TO_CHAR(rcv);
	out = HAK_SMOOI_TO_OOP(code);
	HAK_STACK_SETRET(hak, nargs, out);
	return HAK_PF_SUCCESS;
}

static hak_pfrc_t pf_core_smooi_to_char (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t rcv, out;
	hak_ooi_t code;
	hak_oow_t maxcode;

	rcv = HAK_STACK_GETARG(hak, nargs, 0);
	if (!HAK_OOP_IS_SMOOI(rcv))
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "receiver not SmallInteger - %O", rcv);
		return HAK_PF_FAILURE;
	}

	/* a code has to survive two separate limits: what hak_ooch_t can store, and
	 * what the character tag leaves room for in an oop. the storage type is the
	 * smaller one on the usual builds, but a 32-bit wide-character build has only
	 * HAK_CHAR_BITS of oop payload against a 32-bit hak_ooch_t, so take whichever
	 * is tighter instead of assuming either.
	 *
	 * [NOTE] HAK_CHAR_TO_OOP() shifts the value up and lets whatever falls off
	 * the top go. without this check -1 came back as the last character of the
	 * range and 0x110000 came back as '\0', neither of them reported. */
	maxcode = (hak_oow_t)HAK_TYPE_MAX(hak_oochu_t);
	if (maxcode > HAK_CHAR_MAX) maxcode = HAK_CHAR_MAX;

	code = HAK_OOP_TO_SMOOI(rcv);
	if (code < HAK_CHAR_MIN || (hak_oow_t)code > maxcode)
	{
		hak_seterrbfmt(hak, HAK_ERANGE, "character code out of range - %O", rcv);
		return HAK_PF_FAILURE;
	}

	out = HAK_CHAR_TO_OOP(code);
	HAK_STACK_SETRET(hak, nargs, out);
	return HAK_PF_SUCCESS;
}


/* (core.hash obj) - the content hash the vm's dictionaries use. fails for an
 * object it cannot hash; String, Symbol, ByteArray and the numbers answer it
 * from their hash method so that hak code and C code probe the same slot. */
static hak_pfrc_t pf_core_hash (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oow_t hv;
	if (hak_hashobj(hak, HAK_STACK_GETARG(hak, nargs, 0), &hv) <= -1) return HAK_PF_FAILURE;
	HAK_STACK_SETRET(hak, nargs, HAK_SMOOI_TO_OOP((hak_ooi_t)hv));
	return HAK_PF_SUCCESS;
}

/* (core.identityHash obj) - Object>>hash and IdentityDictionary */
static hak_pfrc_t pf_core_identity_hash (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oow_t hv;
	if (hak_identityhashobj(hak, HAK_STACK_GETARG(hak, nargs, 0), &hv) <= -1) return HAK_PF_FAILURE;
	HAK_STACK_SETRET(hak, nargs, HAK_SMOOI_TO_OOP((hak_ooi_t)hv));
	return HAK_PF_SUCCESS;
}

/* (core.~* x y ...) - multiply, giving a fixed-point decimal result the scale
 * of the first operand rather than the wider of the two that '*' uses. the
 * digits past that scale are truncated toward zero. */
static hak_pfrc_t pf_number_tmul (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_ooi_t i;
	hak_oop_t arg, ret;

	ret = HAK_STACK_GETARG(hak, nargs, 0);
	for (i = 1; i < nargs; i++)
	{
		arg = HAK_STACK_GETARG(hak, nargs, i);
		ret = hak_tmulnums(hak, ret, arg);
		if (HAK_UNLIKELY(!ret)) return HAK_PF_FAILURE;
	}

	HAK_STACK_SETRET(hak, nargs, ret);
	return HAK_PF_SUCCESS;
}

/* (core.~/ x y ...) - divide, giving a fixed-point decimal result the scale of
 * the dividend rather than the wider of the two that '/' uses. */
static hak_pfrc_t pf_number_tdiv (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_ooi_t i;
	hak_oop_t arg, ret;

	ret = HAK_STACK_GETARG(hak, nargs, 0);
	for (i = 1; i < nargs; i++)
	{
		arg = HAK_STACK_GETARG(hak, nargs, i);
		ret = hak_tdivnums(hak, ret, arg, 0);
		if (HAK_UNLIKELY(!ret)) return HAK_PF_FAILURE;
	}

	HAK_STACK_SETRET(hak, nargs, ret);
	return HAK_PF_SUCCESS;
}

/* [NOTE] query() finds an entry by binary search, so this table has to stay
 *        sorted by name. '~' sorts after every letter, which is why the '~'
 *        entries sit at the end. '!' sorts before every other character, which
 *        is why '!=' sits at the start.
 *
 *        '=' and '~=' compare numbers by value and anything else like eql?
 *        and nql?. '==' and '~~' compare identity like eqv? and nqv?. '!='
 *        is another name for '~='. they match the operators of the same
 *        names in lib/prim.c and the messages in src/object.hak. */
static hak_pfinfo_t pfinfos[] =
{
	{ "!=",                   { HAK_PFBASE_FUNC, hak_pf_number_ne,              2, 2 } },
	{ "*",                    { HAK_PFBASE_FUNC, hak_pf_number_mul,             1, HAK_TYPE_MAX(hak_oow_t) } },
	{ "+",                    { HAK_PFBASE_FUNC, hak_pf_number_add,             1, HAK_TYPE_MAX(hak_oow_t) } },
	{ "-",                    { HAK_PFBASE_FUNC, hak_pf_number_sub,             1, HAK_TYPE_MAX(hak_oow_t) } },
	{ "/",                    { HAK_PFBASE_FUNC, hak_pf_number_div,             1, HAK_TYPE_MAX(hak_oow_t) } },
	{ "<",                    { HAK_PFBASE_FUNC, hak_pf_number_lt,              2, 2 } },
	{ "<=",                   { HAK_PFBASE_FUNC, hak_pf_number_le,              2, 2 } },
	{ "=",                    { HAK_PFBASE_FUNC, hak_pf_number_eq,              2, 2 } },
	{ "==",                   { HAK_PFBASE_FUNC, hak_pf_eqv,                    2, 2 } },
	{ ">",                    { HAK_PFBASE_FUNC, hak_pf_number_gt,              2, 2 } },
	{ ">=",                   { HAK_PFBASE_FUNC, hak_pf_number_ge,              2, 2 } },

/* TODO: add more builtin primitives here... */
	{ "_and",                 { HAK_PFBASE_FUNC, hak_pf_and,                    2,  HAK_TYPE_MAX(hak_oow_t) } },
	{ "_or",                  { HAK_PFBASE_FUNC, hak_pf_or,                     2,  HAK_TYPE_MAX(hak_oow_t) } },
	{ "abs",                  { HAK_PFBASE_FUNC, hak_pf_number_abs,             1,  1 } },

	{ "active-process",       { HAK_PFBASE_FUNC, hak_pf_process_current,        0,  0 } },

	{ "array?",               { HAK_PFBASE_FUNC, hak_pf_is_array,               1,  1 } },
	{ "basicAt",              { HAK_PFBASE_FUNC, pf_core_basic_at,              2,  2 } },
	{ "basicAtPut",           { HAK_PFBASE_FUNC, pf_core_basic_at_put,          3,  3 } },
	{ "basicNew",             { HAK_PFBASE_FUNC, pf_core_basic_new,             1,  2 } },
	{ "basicSize",            { HAK_PFBASE_FUNC, pf_core_basic_size,            1,  1 } },

	{ "bit-and",              { HAK_PFBASE_FUNC, hak_pf_integer_band,           2,  2 } },
	{ "bit-left-shift",       { HAK_PFBASE_FUNC, hak_pf_integer_blshift,        2,  2 } },
	{ "bit-not",              { HAK_PFBASE_FUNC, hak_pf_integer_bnot,           1,  1 } },
	{ "bit-or",               { HAK_PFBASE_FUNC, hak_pf_integer_bor,            2,  2 } },
	{ "bit-right-shift",      { HAK_PFBASE_FUNC, hak_pf_integer_brshift,        2,  2 } },
	{ "bit-shift",            { HAK_PFBASE_FUNC, hak_pf_integer_bshift,         2,  2 } },
	{ "bit-xor",              { HAK_PFBASE_FUNC, hak_pf_integer_bxor,           2,  2 } },

	{ "boolean?",             { HAK_PFBASE_FUNC, hak_pf_is_boolean,             1,  1 } },
	{ "bytearray?",           { HAK_PFBASE_FUNC, hak_pf_is_bytearray,           1,  1 } },
	{ "car",                  { HAK_PFBASE_FUNC, pf_core_car,                   1,  1 } },
	{ "cdr",                  { HAK_PFBASE_FUNC, pf_core_cdr,                   1,  1 } },
	{ "char-to-smooi",        { HAK_PFBASE_FUNC, pf_core_char_to_smooi,         1,  1 } },
	{ "character?",           { HAK_PFBASE_FUNC, hak_pf_is_character,           1,  1 } },
	{ "class-superclass",     { HAK_PFBASE_FUNC, pf_core_class_superclass,      1,  1 } },
	{ "class?",               { HAK_PFBASE_FUNC, hak_pf_is_class,               1,  1 } },
	{ "className",            { HAK_PFBASE_FUNC, pf_core_class_name,            1,  1 } },
	{ "classOf",              { HAK_PFBASE_FUNC, pf_core_class_of,              1,  1 } },
	{ "classRespondsTo",      { HAK_PFBASE_FUNC, pf_core_class_responds_to,     2,  2 } },
	{ "cons",                 { HAK_PFBASE_FUNC, pf_core_cons,                  2,  2 } },

	{ "decode-chars",         { HAK_PFBASE_FUNC, pf_core_decode_chars,          1,  4 } },
	{ "dictionary?",          { HAK_PFBASE_FUNC, hak_pf_is_dictionary,          1,  1 } },
	{ "div",                  { HAK_PFBASE_FUNC, hak_pf_integer_quo,            1,  HAK_TYPE_MAX(hak_oow_t) } },
	{ "encode-chars",         { HAK_PFBASE_FUNC, pf_core_encode_chars,          1,  4 } },

	{ "eqk?",                 { HAK_PFBASE_FUNC, hak_pf_eqk,                    2,  2 } }, /* equal kind? */
	{ "eql?",                 { HAK_PFBASE_FUNC, hak_pf_eql,                    2,  2 } }, /* equal by value */
	{ "eqv?",                 { HAK_PFBASE_FUNC, hak_pf_eqv,                    2,  2 } }, /* equal by identity */

	{ "error?",               { HAK_PFBASE_FUNC, hak_pf_is_error,               1,  1 } },
	{ "fork",                 { HAK_PFBASE_FUNC, hak_pf_process_fork,           1,  HAK_TYPE_MAX(hak_oow_t) } },
	{ "fun?",                 { HAK_PFBASE_FUNC, hak_pf_is_compiled_block,      1,  1 } },
	{ "gc",                   { HAK_PFBASE_FUNC, hak_pf_gc,                     0,  0 } },
	{ "getb",                 { HAK_PFBASE_FUNC, hak_pf_getb,                   0,  0 } },
	{ "getc",                 { HAK_PFBASE_FUNC, hak_pf_getc,                   0,  0 } },
	{ "gets",                 { HAK_PFBASE_FUNC, hak_pf_gets,                   0,  0 } },
	{ "hash",                 { HAK_PFBASE_FUNC, pf_core_hash,                  1,  1 } },
	{ "identityHash",         { HAK_PFBASE_FUNC, pf_core_identity_hash,         1,  1 } },
	{ "instRespondsTo",       { HAK_PFBASE_FUNC, pf_core_inst_responds_to,      2,  2 } },

	{ "integer?",             { HAK_PFBASE_FUNC, hak_pf_is_integer,             1,  1 } },
	{ "log",                  { HAK_PFBASE_FUNC, hak_pf_log,                    0,  HAK_TYPE_MAX(hak_oow_t) } },
	{ "logf",                 { HAK_PFBASE_FUNC, hak_pf_logf,                   1,  HAK_TYPE_MAX(hak_oow_t) } },
	{ "mdiv",                 { HAK_PFBASE_FUNC, hak_pf_integer_mquo,           1,  HAK_TYPE_MAX(hak_oow_t) } },
	{ "mod",                  { HAK_PFBASE_FUNC, hak_pf_integer_mod,            2,  HAK_TYPE_MAX(hak_oow_t) } },
	{ "nil?",                 { HAK_PFBASE_FUNC, hak_pf_is_nil,                 1,  1 } },
	{ "not",                  { HAK_PFBASE_FUNC, hak_pf_not,                    1,  1 } },
	{ "nqk?",                 { HAK_PFBASE_FUNC, hak_pf_nqk,                    2,  2 } },
	{ "nql?",                 { HAK_PFBASE_FUNC, hak_pf_nql,                    2,  2 } },
	{ "nqv?",                 { HAK_PFBASE_FUNC, hak_pf_nqv,                    2,  2 } },

	{ "numeric?",             { HAK_PFBASE_FUNC, hak_pf_is_numeric,             1,  1 } },
	{ "object-new",           { HAK_PFBASE_FUNC, hak_pf_object_new,             1,  2 } },

	{ "object?",              { HAK_PFBASE_FUNC, hak_pf_is_object,              1,  1 } },
	{ "primAt",               { HAK_PFBASE_FUNC, pf_core_prim_at,               2,  2 } },
	{ "primAtPut",            { HAK_PFBASE_FUNC, pf_core_prim_at_put,           3,  3 } },

	{ "printf",               { HAK_PFBASE_FUNC, hak_pf_printf,                 1,  HAK_TYPE_MAX(hak_oow_t) } },
	{ "putb",                 { HAK_PFBASE_FUNC, hak_pf_putb,                   1,  HAK_TYPE_MAX(hak_oow_t) } },
	{ "putc",                 { HAK_PFBASE_FUNC, hak_pf_putc,                   1,  HAK_TYPE_MAX(hak_oow_t) } },
	{ "puts",                 { HAK_PFBASE_FUNC, hak_pf_puts,                   1,  HAK_TYPE_MAX(hak_oow_t) } },
	{ "rem",                  { HAK_PFBASE_FUNC, hak_pf_integer_rem,            2,  HAK_TYPE_MAX(hak_oow_t) } },
	{ "resume",               { HAK_PFBASE_FUNC, hak_pf_process_resume,         1,  1 } },

	{ "scanf",                { HAK_PFBASE_FUNC, hak_pf_scanf,                  1,  1 } },

	{ "sem-group-add",        { HAK_PFBASE_FUNC, hak_pf_semaphore_group_add_semaphore,    1,  2 } },
	{ "sem-group-new",        { HAK_PFBASE_FUNC, hak_pf_semaphore_group_new,              0,  0 } },
	{ "sem-group-remove"  ,   { HAK_PFBASE_FUNC, hak_pf_semaphore_group_remove_semaphore, 1,  2 } },
	{ "sem-group-wait",       { HAK_PFBASE_FUNC, hak_pf_semaphore_group_wait,             1,  1 } },
	{ "sem-new",              { HAK_PFBASE_FUNC, hak_pf_semaphore_new,                    0,  1 } },
	{ "sem-signal",           { HAK_PFBASE_FUNC, hak_pf_semaphore_signal,                 1,  3 } },
	{ "sem-signal-on-input",  { HAK_PFBASE_FUNC, hak_pf_semaphore_signal_on_input,        2,  2 } },
	{ "sem-signal-on-output", { HAK_PFBASE_FUNC, hak_pf_semaphore_signal_on_output,       2,  2 } },
	{ "sem-trywait",          { HAK_PFBASE_FUNC, hak_pf_semaphore_trywait,                1,  1 } },
	{ "sem-unsignal",         { HAK_PFBASE_FUNC, hak_pf_semaphore_unsignal,               1,  1 } },
	{ "sem-wait",             { HAK_PFBASE_FUNC, hak_pf_semaphore_wait,                   1,  1 } },

	{ "slice",                { HAK_PFBASE_FUNC, pf_core_slice,                 3,  3 } },
	{ "smooi-to-char",        { HAK_PFBASE_FUNC, pf_core_smooi_to_char,         1,  1 } },
	{ "smptr?",               { HAK_PFBASE_FUNC, hak_pf_is_smptr,               1,  1 } },
	{ "sprintf",              { HAK_PFBASE_FUNC, hak_pf_sprintf,                1,  HAK_TYPE_MAX(hak_oow_t) } },
	{ "sqrt",                 { HAK_PFBASE_FUNC, hak_pf_number_sqrt,            1,  1 } },

	{ "sscanf",               { HAK_PFBASE_FUNC, hak_pf_sscanf,                 2,  2 } },
	{ "string?",              { HAK_PFBASE_FUNC, hak_pf_is_string,              1,  1 } },
	{ "suspend",              { HAK_PFBASE_FUNC, hak_pf_process_suspend,        0,  1 } },
	{ "terminate",            { HAK_PFBASE_FUNC, hak_pf_process_terminate,      0,  1 } },
	{ "terminate-all",        { HAK_PFBASE_FUNC, hak_pf_process_terminate_all,  0,  0 } },
	{ "va-context",           { HAK_PFBASE_FUNC, hak_pf_va_context,             0,  0 } },
	{ "va-count",             { HAK_PFBASE_FUNC, hak_pf_va_count,               0,  1 } },
	{ "va-get",               { HAK_PFBASE_FUNC, hak_pf_va_get,                 1,  2 } },
	{ "yield",                { HAK_PFBASE_FUNC, hak_pf_process_yield,          0,  0 } },

	{ "~*",                   { HAK_PFBASE_FUNC, pf_number_tmul,                1,  HAK_TYPE_MAX(hak_oow_t) } },
	{ "~/",                   { HAK_PFBASE_FUNC, pf_number_tdiv,                1,  HAK_TYPE_MAX(hak_oow_t) } },
	{ "~=",                   { HAK_PFBASE_FUNC, hak_pf_number_ne,              2,  2 } },
	{ "~~",                   { HAK_PFBASE_FUNC, hak_pf_nqv,                    2,  2 } },
};

/* ------------------------------------------------------------------------ */

static hak_pfbase_t* query (hak_t* hak, hak_mod_t* mod, const hak_ooch_t* name, hak_oow_t namelen)
{
	return hak_findpfbase(hak, pfinfos, HAK_COUNTOF(pfinfos), name, namelen);
}

static void unload (hak_t* hak, hak_mod_t* mod)
{
}

int hak_mod_core (hak_t* hak, hak_mod_t* mod)
{
	mod->query = query;
	mod->unload = unload; 
	mod->ctx = HAK_NULL;
	return 0;
}
