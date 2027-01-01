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

/* an instance of a class declared #guarded, or of a subclass of one. the
 * virtual machine trusts the slots of such an object - a class, a context, a
 * process - so hak code is neither to write them nor to read them by
 * position. a read would hand out what the object holds, such as a class's
 * method dictionary, and that is not guarded itself. the superclass walk makes
 * a subclass of Semaphore as safe as a Semaphore without asking the subclass
 * to repeat the attribute. */
static int class_is_guarded (hak_t* hak, hak_oop_t c)
{
	for (; c != hak->_nil; c = ((hak_oop_class_t)c)->superclass)
	{
		hak_ooi_t selfspec = HAK_OOP_TO_SMOOI(((hak_oop_class_t)c)->selfspec);
		if (HAK_CLASS_SELFSPEC_FLAGS(selfspec) & HAK_CLASS_SELFSPEC_FLAG_GUARDED) return 1;
	}
	return 0;
}

static int is_guarded (hak_t* hak, hak_oop_t obj)
{
	return HAK_OOP_IS_POINTER(obj) && class_is_guarded(hak, HAK_CLASSOF(hak, obj));
}

static hak_pfrc_t __object_at (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs, int span_fixed)
{
	hak_oop_t obj, val;
	hak_oop_t pos;
	hak_oow_t index;
	hak_oop_class_t _class;

	obj = HAK_STACK_GETARG(hak, nargs, 0);
	pos = HAK_STACK_GETARG(hak, nargs, 1);

	/* a guarded object is refused first, as in __object_at_put() */
	if (is_guarded(hak, obj))
	{
		hak_seterrbfmt(hak, HAK_EPERM, "receiver guarded - %O", obj);
		return HAK_PF_FAILURE;
	}

	/* object-at reaches the indexed slots only, so the receiver needs some.
	 * object-slot-at (span_fixed) reaches every slot, named instance variables
	 * included, so it reads a plain object too - a Cons, or an instance of a
	 * class with no indexed part. writing stays with __object_at_put(), which
	 * still wants an indexed receiver. */
	if (!HAK_OOP_IS_POINTER(obj) || (!span_fixed && !HAK_OBJ_GET_FLAGS_FLEXI(obj)))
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

static hak_pfrc_t pf_core_object_at (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	return __object_at(hak, mod, nargs, 0);
}

static hak_pfrc_t pf_core_object_slot_at (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	return __object_at(hak, mod, nargs, 1);
}

static hak_pfrc_t __object_at_put (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs, int span_fixed)
{
	hak_oop_t obj, val;
	hak_oop_t pos;
	hak_oow_t index;
	hak_oop_class_t _class;

	obj = HAK_STACK_GETARG(hak, nargs, 0);
	pos = HAK_STACK_GETARG(hak, nargs, 1);
	val = HAK_STACK_GETARG(hak, nargs, 2);

	/* a guarded object is refused first, so that it gives the same answer
	 * whether or not it has an indexed part */
	if (is_guarded(hak, obj))
	{
		hak_seterrbfmt(hak, HAK_EPERM, "receiver guarded - %O", obj);
		return HAK_PF_FAILURE;
	}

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
			/* the bound is the indexed part, as in __object_at() */
			hak_seterrbfmt(hak, HAK_EINVAL, "position(%zd) out of range - negative or greater than or equal to %zu", index, (hak_ooi_t)flexi);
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

		/* a value that does not fit the slot is refused, not cut down to fit.
		 * the messages are the ones POP_INTO_BYTEARRAY gives for #b[300] */
		case HAK_OBJ_TYPE_BYTE:
		{
			hak_ooi_t b;
			if (!HAK_OOP_IS_SMOOI(val) || (b = HAK_OOP_TO_SMOOI(val)) < 0 || b > HAK_TYPE_MAX(hak_oob_t))
			{
				hak_seterrbfmt(hak, HAK_ERANGE, "not a byte or out of byte range - %O", val);
				return HAK_PF_FAILURE;
			}
			HAK_OBJ_SET_BYTE_VAL(obj, index, b);
			break;
		}

		case HAK_OBJ_TYPE_HALFWORD:
		{
			hak_oow_t w;
			/* hak_inttooow_noseterr() answers 0 for a non-integer or a big
			 * integer out of range, and -1 for a negative number */
			if (hak_inttooow_noseterr(hak, val, &w) <= 0 || w > HAK_TYPE_MAX(hak_oohw_t))
			{
				hak_seterrbfmt(hak, HAK_ERANGE, "not a half word or out of half word range - %O", val);
				return HAK_PF_FAILURE;
			}
			HAK_OBJ_SET_HALFWORD_VAL(obj, index, w);
			break;
		}

		case HAK_OBJ_TYPE_WORD:
		{
			hak_oow_t w;
			if (hak_inttooow_noseterr(hak, val, &w) <= 0)
			{
				hak_seterrbfmt(hak, HAK_ERANGE, "not a word or out of word range - %O", val);
				return HAK_PF_FAILURE;
			}
			HAK_OBJ_SET_WORD_VAL(obj, index, w);
			break;
		}

		default:
			goto unindexable;
	}


	HAK_STACK_SETRET(hak, nargs, val);
	return HAK_PF_SUCCESS;
}

static hak_pfrc_t pf_core_object_at_put (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	return __object_at_put(hak, mod, nargs, 0);
}

static hak_pfrc_t pf_core_object_slot_at_put (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	return __object_at_put(hak, mod, nargs, 1);
}

/* (core.object-slot-size obj) -> the number of slots object-slot-at reaches:
 * the named instance variables and the indexed slots after them. this is what
 * object-size answered when it was still called basicSize. */
static hak_pfrc_t pf_core_object_slot_size (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t src;
	hak_oop_t size;

	src = HAK_STACK_GETARG(hak, nargs, 0);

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

/* (core.object-size obj) -> the number of indexed slots, the ones object-at
 * and object-at-put reach. the named instance variables sit in front of them
 * and are not counted, so the last valid position is always this minus 1.
 * an object with no indexed part answers 0.
 *
 * this used to answer the whole size, named instance variables included,
 * which is the range of object-slot-at instead. a subclass of Array with an
 * instance variable then reported one element too many. object-slot-size
 * answers the whole size now. */
static hak_pfrc_t pf_core_object_size (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t src;
	hak_oop_t size;
	hak_oow_t count;

	src = HAK_STACK_GETARG(hak, nargs, 0);

	if (!HAK_OOP_IS_POINTER(src))
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "source not sizable - %O", src);
		return HAK_PF_FAILURE;
	}

	count = 0;
	if (HAK_OBJ_GET_FLAGS_FLEXI(src))
	{
		hak_oop_class_t _class;
		hak_oow_t fixed;

		/* the same split __object_at() makes */
		_class = (hak_oop_class_t)HAK_CLASSOF(hak, src);
		fixed = HAK_CLASS_SPEC_NAMED_INSTVARS(HAK_OOP_TO_SMOOI(_class->spec));
		count = HAK_OBJ_GET_SIZE(src) - fixed;
	}

	size = hak_oowtoint(hak, count);
	if (!size) return HAK_PF_FAILURE;

	HAK_STACK_SETRET(hak, nargs, size);
	return HAK_PF_SUCCESS;
}

/* ------------------------------------------------------------------------ *
 * CONS CELLS
 *
 * A data list written #(1 2 3) is a chain of Cons cells, and a Cons keeps its
 * head and tail in named instance variables rather than indexed slots. That
 * put it outside the reach of basicAt and primAt, both of which required a
 * flexi (indexed) receiver, so a list was previously opaque to hak code. These
 * three give the class library what it needs to walk one and to build one.
 * object-slot-at, primAt's successor, now reads a Cons too, but it can't
 * build one and these stay the way to use a list.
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

/* (core.object-class obj) -> the class of obj
 *
 * class-name answers a string, which is no use for building something of the
 * same kind as the receiver. This answers the class itself, so that a method
 * can do what Smalltalk spells "self species new:" - collect and select on a
 * String returning a String rather than an Array of characters.
 *
 * HAK_CLASSOF() copes with a value encoded into the pointer - a small integer,
 * a character, an error or a small pointer - so this is total: every object has
 * a class.
 */
static hak_pfrc_t pf_core_object_class (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t obj;
	obj = HAK_STACK_GETARG(hak, nargs, 0);
	HAK_STACK_SETRET(hak, nargs, (hak_oop_t)HAK_CLASSOF(hak, obj));
	return HAK_PF_SUCCESS;
}

/* (core.object-new class [size]) -> a new instance of class, with size
 * indexed slots if given */
static hak_pfrc_t pf_core_object_new (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t obj;
	hak_oop_t _class;
	hak_oow_t size = 0;

	_class = HAK_STACK_GETARG(hak, nargs, 0);
	if (!HAK_IS_CLASS(hak, _class))
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "not a class - %O", _class);
		return HAK_PF_FAILURE;
	}

	if (nargs >= 2)
	{
		int n;
		hak_oop_t sz;

		sz = HAK_STACK_GETARG(hak, nargs, 1);
		n = hak_inttooow_noseterr(hak, sz, &size);
		if (n <= 0)
		{
			hak_seterrbfmt(hak, HAK_EINVAL, "invalid size - %O", sz);
			return HAK_PF_FAILURE;
		}
	}

	obj = hak_instantiate(hak, (hak_oop_class_t)_class, HAK_NULL, size);
	if (HAK_UNLIKELY(!obj)) return HAK_PF_FAILURE;

	HAK_STACK_SETRET(hak, nargs, obj);
	return HAK_PF_SUCCESS;
}

/* (core.object? x) -> true unless x is a class */
static hak_pfrc_t pf_core_is_object (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t rv, x;
	x = HAK_STACK_GETARG(hak, nargs, 0);
	/*rv = (HAK_IS_INSTANCE(hak, x))? hak->_true: hak->_false;*/
	rv = (!HAK_IS_CLASS(hak, x))? hak->_true: hak->_false; /* true if not a class object itself */
	HAK_STACK_SETRET(hak, nargs, rv);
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
		hak_seterrbfmt(hak, HAK_EINVAL, "receiver not class - %O", obj);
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

static hak_pfrc_t pf_core_object_responds_to (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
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

/* (core.object-slice obj pos len [class]) -> a new object of class with the len
 * indexed slots of obj from position pos. it was called slice.
 *
 * it is strict like object-at and like smalltalk's copyFrom:to:. pos and len
 * count over the indexed part only, as object-at does, and the range must lie
 * within it. an empty range, pos up to the size and len 0, is allowed. the
 * named instance variables of the new object are nil, as basicNew leaves them.
 *
 * class is the species of obj - the class of what is made from it. it is the
 * class of obj if not given. IndexedCollection:slice passes (self:species), so
 * that a slice of a Symbol is a String and not a Symbol nobody interned. the
 * class must be indexed with the element type of obj, and neither #limited nor
 * #guarded - a new Symbol, big integer or Process is not to be made this way. */
static hak_pfrc_t pf_core_object_slice (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t src, slice, a1, a2;
	hak_oop_class_t src_class, dst_class;
	hak_oow_t pos, len, flexi, sfix, dfix, i;
	hak_ooi_t spec, selfspec;

	src = HAK_STACK_GETARG(hak, nargs, 0);
	a1 = HAK_STACK_GETARG(hak, nargs, 1);
	a2 = HAK_STACK_GETARG(hak, nargs, 2);

	/* a slice reads the slots of the source by position - see is_guarded() */
	if (is_guarded(hak, src))
	{
		hak_seterrbfmt(hak, HAK_EPERM, "receiver guarded - %O", src);
		return HAK_PF_FAILURE;
	}

	if (!HAK_OOP_IS_POINTER(src) || !HAK_OBJ_GET_FLAGS_FLEXI(src))
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "receiver not indexable - %O", src);
		return HAK_PF_FAILURE;
	}

	if (hak_inttooow_noseterr(hak, a1, &pos) <= 0)
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "position not valid - %O", a1);
		return HAK_PF_FAILURE;
	}
	if (hak_inttooow_noseterr(hak, a2, &len) <= 0)
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "length not valid - %O", a2);
		return HAK_PF_FAILURE;
	}

	src_class = (hak_oop_class_t)HAK_OBJ_GET_CLASS(src);
	sfix = HAK_CLASS_SPEC_NAMED_INSTVARS(HAK_OOP_TO_SMOOI(src_class->spec));
	flexi = HAK_OBJ_GET_SIZE(src) - sfix;
	if (pos > flexi || len > flexi - pos)
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "position(%zu) and length(%zu) out of range - size %zu", pos, len, flexi);
		return HAK_PF_FAILURE;
	}

	if (nargs >= 4)
	{
		hak_oop_t c = HAK_STACK_GETARG(hak, nargs, 3);
		if (!HAK_IS_CLASS(hak, c))
		{
			hak_seterrbfmt(hak, HAK_EINVAL, "not a class - %O", c);
			return HAK_PF_FAILURE;
		}
		dst_class = (hak_oop_class_t)c;
	}
	else dst_class = src_class;

	spec = HAK_OOP_TO_SMOOI(dst_class->spec);
	selfspec = HAK_OOP_TO_SMOOI(dst_class->selfspec);
	if ((HAK_CLASS_SELFSPEC_FLAGS(selfspec) & HAK_CLASS_SELFSPEC_FLAG_LIMITED) || class_is_guarded(hak, (hak_oop_t)dst_class))
	{
		/* #abc sliced into a Symbol, say. pass a class such as String */
		hak_seterrbfmt(hak, HAK_EPERM, "class %O not to be instantiated by slicing", dst_class);
		return HAK_PF_FAILURE;
	}
	if (!HAK_CLASS_SPEC_IS_INDEXED(spec) || HAK_CLASS_SPEC_INDEXED_TYPE(spec) != HAK_OBJ_GET_FLAGS_TYPE(src))
	{
		hak_seterrbfmt(hak, HAK_EINVAL, "class %O not of the kind of %O", dst_class, src);
		return HAK_PF_FAILURE;
	}
	dfix = HAK_CLASS_SPEC_NAMED_INSTVARS(spec);

	slice = hak_instantiate(hak, dst_class, HAK_NULL, len);
	if (HAK_UNLIKELY(!slice)) return HAK_PF_FAILURE;
	src = HAK_STACK_GETARG(hak, nargs, 0); /* re-read - the gc may have run */

	/* both indexed parts begin after the named instance variables, as the
	 * positions of object-at do */
	switch (HAK_OBJ_GET_FLAGS_TYPE(src))
	{
		case HAK_OBJ_TYPE_OOP:
			for (i = 0; i < len; i++) HAK_OBJ_GET_OOP_VAL(slice, dfix + i) = HAK_OBJ_GET_OOP_VAL(src, sfix + pos + i);
			break;

		case HAK_OBJ_TYPE_CHAR:
			for (i = 0; i < len; i++) HAK_OBJ_GET_CHAR_VAL(slice, dfix + i) = HAK_OBJ_GET_CHAR_VAL(src, sfix + pos + i);
			break;

		case HAK_OBJ_TYPE_BYTE:
			for (i = 0; i < len; i++) HAK_OBJ_GET_BYTE_VAL(slice, dfix + i) = HAK_OBJ_GET_BYTE_VAL(src, sfix + pos + i);
			break;

		case HAK_OBJ_TYPE_HALFWORD:
			for (i = 0; i < len; i++) HAK_OBJ_GET_HALFWORD_VAL(slice, dfix + i) = HAK_OBJ_GET_HALFWORD_VAL(src, sfix + pos + i);
			break;

		case HAK_OBJ_TYPE_WORD:
			for (i = 0; i < len; i++) HAK_OBJ_GET_WORD_VAL(slice, dfix + i) = HAK_OBJ_GET_WORD_VAL(src, sfix + pos + i);
			break;

		default:
			hak_seterrbfmt(hak, HAK_EINVAL, "receiver not indexable - %O", src);
			return HAK_PF_FAILURE;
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

/* (core.identity-hash obj) - Object>>hash and IdentityDictionary */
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

/* ------------------------------------------------------------------------ *
 * LOGGING AND GC
 * ------------------------------------------------------------------------ */

static void log_char_object (hak_t* hak, hak_bitmask_t mask, hak_oop_char_t msg)
{
	hak_ooi_t n;
	hak_oow_t rem;
	const hak_ooch_t* ptr;

	HAK_ASSERT(hak, HAK_OBJ_GET_FLAGS_TYPE(msg) == HAK_OBJ_TYPE_CHAR);

	rem = HAK_OBJ_GET_SIZE(msg);
	ptr = msg->slot;

start_over:
	while (rem > 0)
	{
		if (*ptr == '\0')
		{
			n = hak_logbfmt(hak, mask, "%jc", *ptr);
			HAK_ASSERT(hak, n == 1);
			rem -= n;
			ptr += n;
			goto start_over;
		}

		n = hak_logbfmt(hak, mask, "%.*js", rem, ptr);
		if (n <= -1) break;
		if (n == 0)
		{
			/* to skip the unprinted character.
			 * actually, this check is not needed because of '\0' skipping
			 * at the beginning  of the loop */
			n = hak_logbfmt(hak, mask, "%jc", *ptr);
			HAK_ASSERT(hak, n == 1);
		}
		rem -= n;
		ptr += n;
	}
}

static hak_pfrc_t pf_core_log (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
/* TODO: accept log level */
	hak_oop_t msg;
	hak_bitmask_t mask;
	hak_ooi_t k;

	/*level = HAK_STACK_GET(hak, hak->sp - nargs + 1);
	if (!HAK_OOP_IS_SMOOI(level)) mask = HAK_LOG_APP | HAK_LOG_INFO;
	else mask = HAK_LOG_APP | HAK_OOP_TO_SMOOI(level);*/
	mask = HAK_LOG_APP | HAK_LOG_FATAL; /* TODO: accept logging level .. */

	for (k = 0; k < nargs; k++)
	{
		msg = HAK_STACK_GETARG(hak, nargs, k);

		if (msg == hak->_nil || msg == hak->_true || msg == hak->_false)
		{
			goto dump_object;
		}
		else if (HAK_OOP_IS_CHAR(msg))
		{
			hak_logbfmt(hak, mask, "%jc", HAK_OOP_TO_CHAR(msg));
		}
		else if (HAK_OOP_IS_POINTER(msg))
		{
			if (HAK_OBJ_GET_FLAGS_TYPE(msg) == HAK_OBJ_TYPE_CHAR)
			{
				log_char_object(hak, mask, (hak_oop_char_t)msg);
			}
			else if (HAK_OBJ_GET_FLAGS_TYPE(msg) == HAK_OBJ_TYPE_OOP)
			{
				/* visit only 1-level down into an array-like object */
				hak_oop_t inner;
				hak_oow_t i;

				if (HAK_OBJ_GET_CLASS(msg) != (hak_oop_t)hak->c_array) goto dump_object;

				for (i = 0; i < HAK_OBJ_GET_SIZE(msg); i++)
				{
					inner = ((hak_oop_oop_t)msg)->slot[i];

					if (i > 0) hak_logbfmt(hak, mask, " ");
					if (HAK_OOP_IS_CHAR(inner))
					{
						hak_logbfmt(hak, mask, "%jc", HAK_OOP_TO_CHAR(inner));
					}
					else if (HAK_OOP_IS_POINTER(inner) && HAK_OBJ_GET_FLAGS_TYPE(inner) == HAK_OBJ_TYPE_CHAR)
					{
						log_char_object(hak, mask, (hak_oop_char_t)inner);
					}
					else
					{
						hak_logbfmt(hak, mask, "%O", inner);
					}
				}
			}
			else goto dump_object;
		}
		else
		{
		dump_object:
			hak_logbfmt(hak, mask, "%O", msg);
		}
	}

	HAK_STACK_SETRET(hak, nargs, hak->_nil);
	return HAK_PF_SUCCESS;
}

static hak_pfrc_t pf_core_logf (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	if (hak_logfmtcallstack(hak, nargs) <= -1)
	{
		HAK_STACK_SETRETTOERRNUM(hak, nargs);
	}
	else
	{
/* TODO: better return code? */
		HAK_STACK_SETRET(hak, nargs, hak->_nil);
	}

	return HAK_PF_SUCCESS;
}

/* (core.gc) - run a full garbage collection */
static hak_pfrc_t pf_core_gc (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_gc(hak, 1);
	HAK_STACK_SETRET(hak, nargs, hak->_nil);
	return HAK_PF_SUCCESS;
}

/* ------------------------------------------------------------------------ *
 * PREDICATES AND BOOLEAN FUNCTIONS
 *
 * eqv?, eql?, nqv?, nql?, nil? and not stay in lib/prim.c because they have a
 * global name too. these are reached through core. only.
 * ------------------------------------------------------------------------ */

static hak_pfrc_t pf_core_eqk (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	/* equal kind? */
	hak_oop_t a0, a1, rv;

	a0 = HAK_STACK_GETARG(hak, nargs, 0);
	a1 = HAK_STACK_GETARG(hak, nargs, 1);

	rv = (HAK_CLASSOF(hak, a0) == HAK_CLASSOF(hak, a1)? hak->_true: hak->_false);

	HAK_STACK_SETRET(hak, nargs, rv);
	return HAK_PF_SUCCESS;
}

static hak_pfrc_t pf_core_nqk (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	/* not equal kind? */
	hak_oop_t a0, a1, rv;

	a0 = HAK_STACK_GETARG(hak, nargs, 0);
	a1 = HAK_STACK_GETARG(hak, nargs, 1);

	rv = (HAK_CLASSOF(hak, a0) != HAK_CLASSOF(hak, a1)? hak->_true: hak->_false);

	HAK_STACK_SETRET(hak, nargs, rv);
	return HAK_PF_SUCCESS;
}

static hak_pfrc_t pf_core_is_boolean (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t rv, x;
	x = HAK_STACK_GETARG(hak, nargs, 0);
	rv = (HAK_IS_TRUE(hak, x) || HAK_IS_FALSE(hak, x))? hak->_true: hak->_false;
	HAK_STACK_SETRET(hak, nargs, rv);
	return HAK_PF_SUCCESS;
}

static hak_pfrc_t pf_core_is_character (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t rv, x;
	x = HAK_STACK_GETARG(hak, nargs, 0);
	rv = (HAK_OOP_IS_CHAR(x))? hak->_true: hak->_false;
	HAK_STACK_SETRET(hak, nargs, rv);
	return HAK_PF_SUCCESS;
}

static hak_pfrc_t pf_core_is_error (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t rv, x;
	x = HAK_STACK_GETARG(hak, nargs, 0);
	rv = (HAK_OOP_IS_ERROR(x))? hak->_true: hak->_false;
	HAK_STACK_SETRET(hak, nargs, rv);
	return HAK_PF_SUCCESS;
}

static hak_pfrc_t pf_core_is_smptr (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t rv, x;
	x = HAK_STACK_GETARG(hak, nargs, 0);
	rv = (HAK_OOP_IS_SMPTR(x))? hak->_true: hak->_false;
	HAK_STACK_SETRET(hak, nargs, rv);
	return HAK_PF_SUCCESS;
}

static hak_pfrc_t pf_core_is_integer (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t rv, x;
	x = HAK_STACK_GETARG(hak, nargs, 0);
	rv = (hak_isint(hak, x))? hak->_true: hak->_false;
	HAK_STACK_SETRET(hak, nargs, rv);
	return HAK_PF_SUCCESS;
}

static hak_pfrc_t pf_core_is_numeric (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t rv, x;
	x = HAK_STACK_GETARG(hak, nargs, 0);
	rv = (hak_isint(hak, x) || HAK_IS_FPDEC(hak, x))? hak->_true: hak->_false;
	HAK_STACK_SETRET(hak, nargs, rv);
	return HAK_PF_SUCCESS;
}

static hak_pfrc_t pf_core_is_string (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t rv, x;
	x = HAK_STACK_GETARG(hak, nargs, 0);
	rv = (HAK_IS_STRING(hak, x))? hak->_true: hak->_false;
	HAK_STACK_SETRET(hak, nargs, rv);
	return HAK_PF_SUCCESS;
}

static hak_pfrc_t pf_core_is_array (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t rv, x;
	x = HAK_STACK_GETARG(hak, nargs, 0);
	rv = (HAK_IS_ARRAY(hak, x))? hak->_true: hak->_false;
	HAK_STACK_SETRET(hak, nargs, rv);
	return HAK_PF_SUCCESS;
}

static hak_pfrc_t pf_core_is_bytearray (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t rv, x;
	x = HAK_STACK_GETARG(hak, nargs, 0);
	rv = (HAK_IS_BYTEARRAY(hak, x))? hak->_true: hak->_false;
	HAK_STACK_SETRET(hak, nargs, rv);
	return HAK_PF_SUCCESS;
}

static hak_pfrc_t pf_core_is_dictionary (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t x, c;

	x = HAK_STACK_GETARG(hak, nargs, 0);
	for (c = HAK_CLASSOF(hak, x); HAK_IS_CLASS(hak, c); c = ((hak_oop_class_t)c)->superclass)
	{
		if (c == (hak_oop_t)hak->c_dictionary)
		{
			HAK_STACK_SETRET(hak, nargs, hak->_true);
			return HAK_PF_SUCCESS;
		}
	}
	HAK_STACK_SETRET(hak, nargs, hak->_false);
	return HAK_PF_SUCCESS;
}

static hak_pfrc_t pf_core_is_fun (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t rv, x;
	x = HAK_STACK_GETARG(hak, nargs, 0);
	rv = (HAK_IS_COMPILED_BLOCK(hak, x))? hak->_true: hak->_false;
	HAK_STACK_SETRET(hak, nargs, rv);
	return HAK_PF_SUCCESS;
}

static hak_pfrc_t pf_core_is_class (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t rv, x;
	x = HAK_STACK_GETARG(hak, nargs, 0);
	rv = (HAK_IS_CLASS(hak, x))? hak->_true: hak->_false;
	HAK_STACK_SETRET(hak, nargs, rv);
	return HAK_PF_SUCCESS;
}

static hak_pfrc_t pf_core_and (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t arg, rv;
	hak_ooi_t i;

	rv = hak->_true;
	/* the first argument is at 0. the loop used to start at 1, so the first
	 * operand was never looked at - (_or true false) answered false */
	for (i = 0; i < nargs; i++)
	{
		arg = HAK_STACK_GETARG(hak, nargs, i);
		if (arg == hak->_true)
		{
			/* do nothing */
		}
		else if (arg == hak->_false)
		{
			rv = hak->_false;
			break;
		}
		else
		{
			hak_seterrbfmt(hak, HAK_EINVAL, "boolean parameter expected - %O", arg);
			return HAK_PF_FAILURE;
		}
	}

	HAK_STACK_SETRET(hak, nargs, rv);
	return HAK_PF_SUCCESS;
}

static hak_pfrc_t pf_core_or (hak_t* hak, hak_mod_t* mod, hak_ooi_t nargs)
{
	hak_oop_t arg, rv;
	hak_ooi_t i;

	rv = hak->_false;
	/* the first argument is at 0. the loop used to start at 1, so the first
	 * operand was never looked at - (_or true false) answered false */
	for (i = 0; i < nargs; i++)
	{
		arg = HAK_STACK_GETARG(hak, nargs, i);
		if (arg == hak->_true)
		{
			rv = hak->_true;
			break;
		}
		else if (arg == hak->_false)
		{
			/* do nothing */
		}
		else
		{
			hak_seterrbfmt(hak, HAK_EINVAL, "boolean parameter expected - %O", arg);
			return HAK_PF_FAILURE;
		}
	}

	HAK_STACK_SETRET(hak, nargs, rv);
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
	{ "_and",                 { HAK_PFBASE_FUNC, pf_core_and,                   2,  HAK_TYPE_MAX(hak_oow_t) } },
	{ "_or",                  { HAK_PFBASE_FUNC, pf_core_or,                    2,  HAK_TYPE_MAX(hak_oow_t) } },
	{ "abs",                  { HAK_PFBASE_FUNC, hak_pf_number_abs,             1,  1 } },

	{ "active-process",       { HAK_PFBASE_FUNC, hak_pf_process_current,        0,  0 } },

	{ "array?",               { HAK_PFBASE_FUNC, pf_core_is_array,              1,  1 } },

	{ "bit-and",              { HAK_PFBASE_FUNC, hak_pf_integer_band,           2,  2 } },
	{ "bit-left-shift",       { HAK_PFBASE_FUNC, hak_pf_integer_blshift,        2,  2 } },
	{ "bit-not",              { HAK_PFBASE_FUNC, hak_pf_integer_bnot,           1,  1 } },
	{ "bit-or",               { HAK_PFBASE_FUNC, hak_pf_integer_bor,            2,  2 } },
	{ "bit-right-shift",      { HAK_PFBASE_FUNC, hak_pf_integer_brshift,        2,  2 } },
	{ "bit-shift",            { HAK_PFBASE_FUNC, hak_pf_integer_bshift,         2,  2 } },
	{ "bit-xor",              { HAK_PFBASE_FUNC, hak_pf_integer_bxor,           2,  2 } },

	{ "boolean?",             { HAK_PFBASE_FUNC, pf_core_is_boolean,            1,  1 } },
	{ "bytearray?",           { HAK_PFBASE_FUNC, pf_core_is_bytearray,          1,  1 } },
	{ "car",                  { HAK_PFBASE_FUNC, pf_core_car,                   1,  1 } },
	{ "cdr",                  { HAK_PFBASE_FUNC, pf_core_cdr,                   1,  1 } },
	{ "char-to-smooi",        { HAK_PFBASE_FUNC, pf_core_char_to_smooi,         1,  1 } },
	{ "character?",           { HAK_PFBASE_FUNC, pf_core_is_character,          1,  1 } },
	{ "class-name",           { HAK_PFBASE_FUNC, pf_core_class_name,            1,  1 } },
	{ "class-responds-to?",   { HAK_PFBASE_FUNC, pf_core_class_responds_to,     2,  2 } },
	{ "class-superclass",     { HAK_PFBASE_FUNC, pf_core_class_superclass,      1,  1 } },
	{ "class?",               { HAK_PFBASE_FUNC, pf_core_is_class,              1,  1 } },
	{ "cons",                 { HAK_PFBASE_FUNC, pf_core_cons,                  2,  2 } },

	{ "decode-chars",         { HAK_PFBASE_FUNC, pf_core_decode_chars,          1,  4 } },
	{ "dictionary?",          { HAK_PFBASE_FUNC, pf_core_is_dictionary,         1,  1 } },
	{ "div",                  { HAK_PFBASE_FUNC, hak_pf_integer_quo,            1,  HAK_TYPE_MAX(hak_oow_t) } },
	{ "encode-chars",         { HAK_PFBASE_FUNC, pf_core_encode_chars,          1,  4 } },

	{ "eqk?",                 { HAK_PFBASE_FUNC, pf_core_eqk,                   2,  2 } }, /* equal kind? */
	{ "eql?",                 { HAK_PFBASE_FUNC, hak_pf_eql,                    2,  2 } }, /* equal by value */
	{ "eqv?",                 { HAK_PFBASE_FUNC, hak_pf_eqv,                    2,  2 } }, /* equal by identity */

	{ "error?",               { HAK_PFBASE_FUNC, pf_core_is_error,              1,  1 } },
	{ "fork",                 { HAK_PFBASE_FUNC, hak_pf_process_fork,           1,  HAK_TYPE_MAX(hak_oow_t) } },
	{ "fun?",                 { HAK_PFBASE_FUNC, pf_core_is_fun,                1,  1 } },
	{ "gc",                   { HAK_PFBASE_FUNC, pf_core_gc,                    0,  0 } },
	{ "getb",                 { HAK_PFBASE_FUNC, hak_pf_getb,                   0,  0 } },
	{ "getc",                 { HAK_PFBASE_FUNC, hak_pf_getc,                   0,  0 } },
	{ "gets",                 { HAK_PFBASE_FUNC, hak_pf_gets,                   0,  0 } },
	{ "hash",                 { HAK_PFBASE_FUNC, pf_core_hash,                  1,  1 } },
	{ "identity-hash",        { HAK_PFBASE_FUNC, pf_core_identity_hash,         1,  1 } },

	{ "integer?",             { HAK_PFBASE_FUNC, pf_core_is_integer,            1,  1 } },
	{ "log",                  { HAK_PFBASE_FUNC, pf_core_log,                   0,  HAK_TYPE_MAX(hak_oow_t) } },
	{ "logf",                 { HAK_PFBASE_FUNC, pf_core_logf,                  1,  HAK_TYPE_MAX(hak_oow_t) } },
	{ "mdiv",                 { HAK_PFBASE_FUNC, hak_pf_integer_mquo,           1,  HAK_TYPE_MAX(hak_oow_t) } },
	{ "mod",                  { HAK_PFBASE_FUNC, hak_pf_integer_mod,            2,  HAK_TYPE_MAX(hak_oow_t) } },
	{ "nil?",                 { HAK_PFBASE_FUNC, hak_pf_is_nil,                 1,  1 } },
	{ "not",                  { HAK_PFBASE_FUNC, hak_pf_not,                    1,  1 } },
	{ "nqk?",                 { HAK_PFBASE_FUNC, pf_core_nqk,                   2,  2 } },
	{ "nql?",                 { HAK_PFBASE_FUNC, hak_pf_nql,                    2,  2 } },
	{ "nqv?",                 { HAK_PFBASE_FUNC, hak_pf_nqv,                    2,  2 } },

	{ "numeric?",             { HAK_PFBASE_FUNC, pf_core_is_numeric,            1,  1 } },
	{ "object-at",            { HAK_PFBASE_FUNC, pf_core_object_at,             2,  2 } },
	{ "object-at-put",        { HAK_PFBASE_FUNC, pf_core_object_at_put,         3,  3 } },
	{ "object-class",         { HAK_PFBASE_FUNC, pf_core_object_class,          1,  1 } },
	{ "object-new",           { HAK_PFBASE_FUNC, pf_core_object_new,            1,  2 } },
	{ "object-responds-to?",  { HAK_PFBASE_FUNC, pf_core_object_responds_to,    2,  2 } },
	{ "object-size",          { HAK_PFBASE_FUNC, pf_core_object_size,           1,  1 } },
	{ "object-slice",         { HAK_PFBASE_FUNC, pf_core_object_slice,          3,  4 } },
	{ "object-slot-at",       { HAK_PFBASE_FUNC, pf_core_object_slot_at,        2,  2 } },
	{ "object-slot-at-put",   { HAK_PFBASE_FUNC, pf_core_object_slot_at_put,    3,  3 } },
	{ "object-slot-size",     { HAK_PFBASE_FUNC, pf_core_object_slot_size,      1,  1 } },
	{ "object?",              { HAK_PFBASE_FUNC, pf_core_is_object,             1,  1 } },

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

	{ "smooi-to-char",        { HAK_PFBASE_FUNC, pf_core_smooi_to_char,         1,  1 } },
	{ "smptr?",               { HAK_PFBASE_FUNC, pf_core_is_smptr,              1,  1 } },
	{ "sprintf",              { HAK_PFBASE_FUNC, hak_pf_sprintf,                1,  HAK_TYPE_MAX(hak_oow_t) } },
	{ "sqrt",                 { HAK_PFBASE_FUNC, hak_pf_number_sqrt,            1,  1 } },

	{ "sscanf",               { HAK_PFBASE_FUNC, hak_pf_sscanf,                 2,  2 } },
	{ "string?",              { HAK_PFBASE_FUNC, pf_core_is_string,             1,  1 } },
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
