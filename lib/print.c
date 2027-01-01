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


#include <stdio.h>
#define PRINT_STACK_ALIGN 128

enum
{
	PRINT_STACK_CONS,
	PRINT_STACK_ARRAY,
	PRINT_STACK_ARRAY_END,
	PRINT_STACK_INTERVAL,
	PRINT_STACK_INTERVAL_END,
	PRINT_STACK_DIC,
	PRINT_STACK_DIC_END,
	PRINT_STACK_LIST,
	PRINT_STACK_LIST_END
};

typedef struct print_stack_t print_stack_t;
struct print_stack_t
{
	int type;
	hak_oop_t obj;
	hak_oop_t obj2;
	hak_oow_t idx;
	hak_oow_t idx2;
	hak_oop_t container; /* the object whose element is being printed */
};

static HAK_INLINE int push (hak_t* hak, print_stack_t* info)
{
	if (hak->p.s.size >= hak->p.s.capa)
	{
		print_stack_t* tmp;
		hak_oow_t new_capa;

		new_capa = HAK_ALIGN (hak->p.s.capa + 1, PRINT_STACK_ALIGN);
		tmp = (print_stack_t*)hak_reallocmem(hak, hak->p.s.ptr, new_capa * HAK_SIZEOF(*info));
		if (!tmp) return -1;

		hak->p.s.ptr = tmp;
		hak->p.s.capa = new_capa;
	}

	((print_stack_t*)hak->p.s.ptr)[hak->p.s.size] = *info;
	hak->p.s.size++;

	return 0;
}

static HAK_INLINE void pop (hak_t* hak, print_stack_t* info)
{
	HAK_ASSERT(hak, hak->p.s.size > 0);
	hak->p.s.size--;
	*info = ((print_stack_t*)hak->p.s.ptr)[hak->p.s.size];
}

/* ------------------------------------------------------------------------ *
 * CYCLIC DATA
 *
 * data can refer back to itself - an array holding itself, a cell whose car
 * is the cell, a chain whose last cdr leads back into the chain. printing it
 * used to go on for ever. it now prints #<CYCLE> where the data comes round
 * again:
 *
 *   #[1, #<CYCLE>]          an array that holds itself
 *   #(1, 2 . #<CYCLE>)      a chain whose tail leads back into it
 *
 * every entry on the printing stack records the container whose element is
 * being printed. an object that is one of those containers already is not
 * printed again - is_open() tells. a chain is different. its cells follow
 * one another at the same level rather than nest, so a loop along the cdrs
 * never puts a cell on the stack twice. count_chain_cells() finds such a loop
 * before the chain is printed, and the chain stops after its last distinct
 * cell.
 *
 * is_open() looks through the whole stack, so printing data nested n levels
 * deep costs n steps per object.
 * ------------------------------------------------------------------------ */

static int is_open (hak_t* hak, hak_oop_t obj)
{
	hak_oow_t i;
	print_stack_t* s = (print_stack_t*)hak->p.s.ptr;
	for (i = 0; i < hak->p.s.size; i++)
	{
		if (s[i].container == obj) return 1;
	}
	return 0;
}

/* how many distinct cells a chain has if its cdrs loop back into it, or 0 if
 * the chain ends. Brent's algorithm finds the length of the loop first, then
 * where the loop starts */
static hak_oow_t count_chain_cells (hak_t* hak, hak_oop_t head)
{
	hak_oop_t tortoise, hare;
	hak_oow_t power, lam, mu, i;

	power = lam = 1;
	tortoise = head;
	hare = HAK_CONS_CDR(head);
	while (hare != tortoise)
	{
		if (!HAK_IS_CONS(hak, hare)) return 0; /* the chain ends */
		if (power == lam)
		{
			tortoise = hare;
			power <<= 1;
			lam = 0;
		}
		hare = HAK_CONS_CDR(hare);
		lam++;
	}

	tortoise = hare = head;
	for (i = 0; i < lam; i++) hare = HAK_CONS_CDR(hare);
	mu = 0;
	while (tortoise != hare)
	{
		tortoise = HAK_CONS_CDR(tortoise);
		hare = HAK_CONS_CDR(hare);
		mu++;
	}

	return mu + lam;
}

static int print_cycle_tail (hak_t* hak, hak_fmtout_t* fmtout, int json)
{
	return hak_bfmt_out(hak, fmtout, (json? ",#<CYCLE>": " . #<CYCLE>"));
}

enum
{
	WORD_UNDEF,
	WORD_UNDCL,
	WORD_NIL,
	WORD_TRUE,
	WORD_FALSE,

	WORD_SET,
	WORD_PRIM,

	WORD_FUNCTION,
	WORD_BLOCK,
	WORD_CONTEXT,
	WORD_PROCESS,
	WORD_PROCESS_SCHEDULER,
	WORD_SEMAPHORE,
	WORD_SEMAPHORE_GROUP,
	WORD_CLASS,
	WORD_INSTANCE
};

static struct
{
	hak_oow_t  len;
	hak_ooch_t ptr[20];
} word[] =
{
	{  8,  { '#','<','U','N','D','E','F','>' } },
	{  8,  { '#','<','U','N','D','C','L','>' } },
	{  3,  { 'n','i','l' } },
	{  4,  { 't','r','u','e' } },
	{  5,  { 'f','a','l','s','e' } },

	{  6,  { '#','<','S','E','T','>' } },
	{  7,  { '#','<','P','R','I','M','>' } },

	{  11, { '#','<','F','U','N','C','T','I','O','N','>' } },
	{  8,  { '#','<','B','L','O','C','K','>' } },
	{  10, { '#','<','C','O','N','T','E','X','T','>' } },
	{  10, { '#','<','P','R','O','C','E','S','S','>' } },
	{  20, { '#','<','P','R','O','C','E','S','S','-','S','C','H','E','D','U','L','E','R','>' } },
	{  12, { '#','<','S','E','M','A','P','H','O','R','E','>' } },
	{  18, { '#','<','S','E','M','A','P','H','O','R','E','-','G','R','O','U','P','>' } },

	{  8,  { '#','<','C','L','A','S','S','>' } },
	{  11, { '#','<','I','N','S','T','A','N','C','E','>' } }
};

/* the letter of the short JSON escape for c - 'n' for a newline. JSON has
 * only \" \\ \b \f \n \r and \t. 0 for any other character. JSON writes
 * any other control character as \u00XX, such as \u000B for \v. */
static HAK_INLINE int json_escape_letter (hak_oow_t c)
{
	switch (c)
	{
		case '\"': return '\"';
		case '\\': return '\\';
		case '\b': return 'b';
		case '\f': return 'f';
		case '\n': return 'n';
		case '\r': return 'r';
		case '\t': return 't';
		default: return 0;
	}
}

/* print a character inside a double-quoted string. without json, the escape
 * reads back in a hak string literal - "\v", "\x01". with json, it is a JSON
 * escape - "\u000B", "\u0001". any other character goes out as it is in
 * JSON. that includes a character of 0x80 and above in a build whose ooch is
 * a byte, where a string holds its text in an encoding such as UTF-8. */
static HAK_INLINE int print_single_char (hak_t* hak, hak_fmtout_t* fmtout, hak_ooch_t ch, int json)
{
	hak_oochu_t chu = (hak_oochu_t)ch;

	if (json)
	{
		int e = json_escape_letter(chu);
		if (e)
		{
			if (hak_bfmt_out(hak, fmtout, "\\%hc", e) <= -1) return -1;
		}
		else if (chu < ' ')
		{
			if (hak_bfmt_out(hak, fmtout, "\\u%04X", (unsigned int)chu) <= -1) return -1;
		}
		else
		{
			if (hak_bfmt_out(hak, fmtout, "%jc", ch) <= -1) return -1;
		}
		return 0;
	}

	if (chu == '\\' || chu == '\"')
	{
		if (hak_bfmt_out(hak, fmtout, "\\%jc", chu) <= -1) return -1;
	}
#if defined(HAK_OOCH_IS_UCH)
	else if (chu < ' ')
#else
	else if (chu < ' ' || chu >= 0x80)
#endif
	{
		hak_oochu_t escaped;

		switch (chu)
		{
			case '\0':
				escaped = '0';
				break;
			case '\n':
				escaped = 'n';
				break;
			case '\r':
				escaped = 'r';
				break;
			case '\t':
				escaped = 't';
				break;
			case '\f':
				escaped = 'f';
				break;
			case '\b':
				escaped = 'b';
				break;
			case '\v':
				escaped = 'v';
				break;
			case '\a':
				escaped = 'a';
				break;
			default:
				escaped = chu;
				break;
		}

		if (escaped == chu)
		{
		#if (HAK_SIZEOF_OOCH_T >= 4)
			if (chu >= 0x10000u)
			{
				if (hak_bfmt_out(hak, fmtout, "\\U%08X", chu) <= -1) return -1;
			}
			else
		#endif
			{
		#if (HAK_SIZEOF_OOCH_T >= 2)
				if (chu >= 0x100u)
				{
					if (hak_bfmt_out(hak, fmtout, "\\u%04X", chu) <= -1) return -1;
				}
				else
		#endif
				{
					if (hak_bfmt_out(hak, fmtout, "\\x%02X", chu) <= -1) return -1;
				}
			}
		}
		else
		{
			if (hak_bfmt_out(hak, fmtout, "\\%jc", escaped) <= -1) return -1;
		}
	}
	else
	{
		if (hak_bfmt_out(hak, fmtout, "%jc", ch) <= -1) return -1;
	}

	return 0;
}

/* print a character so that it reads back as the same character - 'a', '\n',
 * '\''. print_single_char() escapes a double quote but not a single one,
 * which is the quote that ends a character literal. JSON has no character
 * type, so a character is a one-character string there - "a". */
static int print_char_literal (hak_t* hak, hak_fmtout_t* fmtout, hak_ooch_t ch, int json)
{
	const hak_bch_t* q = json? "\"": "\'";
	if (hak_bfmt_out(hak, fmtout, q) <= -1) return -1;
	if (!json && ch == '\'')
	{
		if (hak_bfmt_out(hak, fmtout, "\\'") <= -1) return -1;
	}
	else
	{
		if (print_single_char(hak, fmtout, ch, json) <= -1) return -1;
	}
	return hak_bfmt_out(hak, fmtout, q);
}

/* the characters of a bare symbol literal - #abc, #a-b?, #+. these mirror
 * is_lead_ident_char() and is_ident_char() in read.c */
static HAK_INLINE int is_symbol_binop_char (hak_ooch_t c)
{
	return c == '&' || c == '*' || c == '+' || c == '-' || c == '/' || c == '%' ||
	       c == '<' || c == '>' || c == '=' || c == '@' || c == '|' || c == '~' || c == '!';
}

static HAK_INLINE int is_symbol_lead_char (hak_ooch_t c)
{
	return hak_is_ooch_alpha(c) || c == '_' || c == '-' || c == '?' || is_symbol_binop_char(c);
}

static HAK_INLINE int is_symbol_char (hak_ooch_t c)
{
	return hak_is_ooch_alnum(c) || c == '_' || c == '-' || c == '?' || is_symbol_binop_char(c);
}

/* print a symbol so that it reads back as the same symbol. a name that the
 * bare form can spell is printed as #abc. anything else is quoted - #"a b".
 * JSON has no symbol type, so a symbol is a string there - "abc". */
static int print_symbol (hak_t* hak, hak_fmtout_t* fmtout, const hak_ooch_t* ptr, hak_oow_t len, int json)
{
	hak_oow_t i;
	int bare;

	bare = !json && len > 0 && is_symbol_lead_char(ptr[0]);
	for (i = 1; bare && i < len; i++)
	{
		if (!is_symbol_char(ptr[i])) bare = 0;
	}

	if (bare) return hak_bfmt_out(hak, fmtout, "#%.*js", len, ptr);

	if (hak_bfmt_out(hak, fmtout, (json? "\"": "#\"")) <= -1) return -1;
	for (i = 0; i < len; i++)
	{
		if (print_single_char(hak, fmtout, ptr[i], json) <= -1) return -1;
	}
	return hak_bfmt_out(hak, fmtout, "\"");
}

/* print a byte inside a double-quoted byte string. JSON has no byte string,
 * so a byte string is a JSON string there, and each byte is the character of
 * the same value. a byte of 0x80 and above is \u00XX. a byte string may hold
 * any byte, and the bytes as they are could make the output invalid UTF-8.
 * the \u00XX form keeps the output valid, and maps back to the one byte. */
static HAK_INLINE int print_single_byte_char (hak_t* hak, hak_fmtout_t* fmtout, hak_bch_t ch, int json)
{
	hak_bchu_t chu = (hak_bchu_t)ch;

	if (json)
	{
		int e = json_escape_letter(chu);
		if (e)
		{
			if (hak_bfmt_out(hak, fmtout, "\\%hc", e) <= -1) return -1;
		}
		else if (chu < ' ' || chu >= 0x80)
		{
			if (hak_bfmt_out(hak, fmtout, "\\u%04X", (unsigned int)chu) <= -1) return -1;
		}
		else
		{
			if (hak_bfmt_out(hak, fmtout, "%hc", ch) <= -1) return -1;
		}
		return 0;
	}

	if (chu == '\\' || chu == '\"')
	{
		if (hak_bfmt_out(hak, fmtout, "\\%hc", chu) <= -1) return -1;
	}
	else if (chu < ' ' || chu >= 0x80)
	{
		/* a byte of 0x80 and above is \xNN in every build. a byte string
		 * holds bytes, not text, and a lone high byte as it is would not
		 * read back - b"\xEC" */
		hak_bchu_t escaped;

		switch (chu)
		{
			case '\0':
				escaped = '0';
				break;
			case '\n':
				escaped = 'n';
				break;
			case '\r':
				escaped = 'r';
				break;
			case '\t':
				escaped = 't';
				break;
			case '\f':
				escaped = 'f';
				break;
			case '\b':
				escaped = 'b';
				break;
			case '\v':
				escaped = 'v';
				break;
			case '\a':
				escaped = 'a';
				break;
			default:
				escaped = chu;
				break;
		}

		if (escaped == chu)
		{
			if (hak_bfmt_out(hak, fmtout, "\\x%02X", chu) <= -1) return -1;
		}
		else
		{
			if (hak_bfmt_out(hak, fmtout, "\\%hc", escaped) <= -1) return -1;
		}
	}
	else
	{
		if (hak_bfmt_out(hak, fmtout, "%hc", ch) <= -1) return -1;
	}

	return 0;
}

static int prints_as_json_string (hak_t* hak, hak_oop_t obj);
static int print_json_key (hak_t* hak, hak_fmtout_t* fmtout, hak_oop_t key);

/* stack_base is the size of the printing stack when this call began. the
 * call pops only what it pushed, so that it can be entered again from inside
 * itself - see print_json_key(). */
static int fmt_object (hak_t* hak, hak_fmtout_t* fmtout, hak_oop_t obj, hak_oow_t stack_base)
{
	hak_oop_t cur;
	print_stack_t ps;
	hak_oop_class_t _class;
	int brand;
	int word_index;
	int json;

	/* [NOTE]
	 *   In the table below, the opening parenthesis for HAK_CONCODE_XLIST is set to "#(".
	 *   "#(" is for QLIST and is for notational purpose in the compiling source.
	 *   When a qlist is compiled, make_cons is used during run-time. the data list(QLIST)
	 *   is in the same format as XLIST. since the actual excutable list is never printable,
	 *   treat QLIST like XLIST for printing. The native column of the HAK_CONCODE_QLIST
	 *   entry is never used. Its json column is used for every list in the json format.
	 *
	 *   The entries in both tables must be in the order of enum hak_concode_t, with
	 *   none missing. HAK_AID() is empty on a pre-C99 compiler and the tables are
	 *   then indexed by position. */
	static const hak_bch_t *opening_parens[][2] =
	{
		                            /* navtive   json */
		HAK_AID(HAK_CONCODE_XLIST)     { "#(",    "(" },
		HAK_AID(HAK_CONCODE_DLIST)     { "$(",    "(" },
		HAK_AID(HAK_CONCODE_ALIST)     { "(",     "(" },
		HAK_AID(HAK_CONCODE_BLIST)     { "(",     "(" },
		HAK_AID(HAK_CONCODE_RANGE)     { "(",     "(" },
		HAK_AID(HAK_CONCODE_PLIST)     { "(",     "(" },
		HAK_AID(HAK_CONCODE_BLOCK)     { "{",     "{" },
		HAK_AID(HAK_CONCODE_ARRAY)     { "#[",    "[" },
		HAK_AID(HAK_CONCODE_BYTEARRAY) { "#b[",   "[" },
		HAK_AID(HAK_CONCODE_CHARARRAY) { "#c[",   "[" },
		HAK_AID(HAK_CONCODE_DIC)       { "#{",    "{" },
		HAK_AID(HAK_CONCODE_QLIST)     { "#(",    "[" },
		HAK_AID(HAK_CONCODE_TUPLE)     { "[",     "[" },
		HAK_AID(HAK_CONCODE_VLIST)     { "|",     "[" },
		HAK_AID(HAK_CONCODE_LIST)      { "#l[",   "[" }
	};

	static const hak_bch_t *closing_parens[][2] =
	{
		HAK_AID(HAK_CONCODE_XLIST)     { ")",     ")" },
		HAK_AID(HAK_CONCODE_DLIST)     { ")",     ")" },
		HAK_AID(HAK_CONCODE_ALIST)     { ")",     ")" },
		HAK_AID(HAK_CONCODE_BLIST)     { ")",     ")" },
		HAK_AID(HAK_CONCODE_RANGE)     { ")",     ")" },
		HAK_AID(HAK_CONCODE_PLIST)     { ")",     ")" },
		HAK_AID(HAK_CONCODE_BLOCK)     { "}",     "}" },
		HAK_AID(HAK_CONCODE_ARRAY)     { "]",     "]" },
		HAK_AID(HAK_CONCODE_BYTEARRAY) { "]",     "]" },
		HAK_AID(HAK_CONCODE_CHARARRAY) { "]",     "]" },
		HAK_AID(HAK_CONCODE_DIC)       { "}",     "}" },
		HAK_AID(HAK_CONCODE_QLIST)     { ")",     "]" },
		HAK_AID(HAK_CONCODE_TUPLE)     { "]",     "]" },
		HAK_AID(HAK_CONCODE_VLIST)     { "|",     "]" },
		HAK_AID(HAK_CONCODE_LIST)      { "]",     "]" }
	};

	static const hak_bch_t* breakers[][2] =
	{
		{ " ",       "," }, /* code list item breaker - (f a b), [1,2] in JSON */
		{ ", ",      "," }, /* data list item breaker - #(1, 2), #[1, 2], #b[1, 2], #c['a', 'b'], #l[1, 2], #{1: 2, 3: 4} */
		{ ": ",      ":" }  /* dictionary key value breaker - #{1: 2} */
	};

	json = !!(fmtout->mask & HAK_LOG_PREFER_JSON);

next:
	if (HAK_OOP_IS_POINTER(obj) && is_open(hak, obj))
	{
		/* the object is being printed already - it contains itself */
		if (hak_bfmt_out(hak, fmtout, "#<CYCLE>") <= -1) return -1;
		goto done;
	}

	_class = (hak_oop_class_t)HAK_CLASSOF(hak, obj);
	brand = HAK_OOP_TO_SMOOI(_class->ibrand);
	switch (brand)
	{
		case HAK_BRAND_SMOOI:
			if (hak_bfmt_out(hak, fmtout, "%zd", HAK_OOP_TO_SMOOI(obj)) <= -1) return -1;
			goto done;

		case HAK_BRAND_SMPTR:
			/* 0pXXXX - the same form the reader takes. see HAK_TOK_SMPTRLIT in read.c */
			if (hak_bfmt_out(hak, fmtout, "0p%zX", (hak_oow_t)HAK_OOP_TO_SMPTR(obj)) <= -1) return -1;
			goto done;

		case HAK_BRAND_ERROR:
			/* 0eNNNN - the same form the reader takes. see HAK_TOK_ERRLIT in read.c */
			if (hak_bfmt_out(hak, fmtout, "0e%zd", (hak_ooi_t)HAK_OOP_TO_ERROR(obj)) <= -1) return -1;
			goto done;

		case HAK_BRAND_CHARACTER:
		{
			if (print_char_literal(hak, fmtout, HAK_OOP_TO_CHAR(obj), json) <= -1) return -1;
			goto done;
		}

		case HAK_BRAND_UNDEF:
			word_index = (HAK_IS_UNDCL(hak, obj)? WORD_UNDCL: WORD_UNDEF);
			goto print_word;

		case HAK_BRAND_NIL:
			if (json)
			{
				/* JSON spells it null */
				if (hak_bfmt_out(hak, fmtout, "null") <= -1) return -1;
				goto done;
			}
			word_index = WORD_NIL;
			goto print_word;

		case HAK_BRAND_TRUE:
			word_index = WORD_TRUE;
			goto print_word;

		case HAK_BRAND_FALSE:
			word_index = WORD_FALSE;
			goto print_word;

		case HAK_BRAND_PBIGINT:
		case HAK_BRAND_NBIGINT:
		{
			hak_oop_t tmp;

			/* -1 to drive hak_inttostr() to not create a new string object.
			 * not using the object memory. the result stays in the temporary
			 * buffer */
			tmp = hak_inttostr(hak, obj, 10 | HAK_INTTOSTR_NONEWOBJ);
			if (!tmp) return -1;

			HAK_ASSERT(hak, (hak_oop_t)tmp == hak->_nil);
			if (hak_bfmt_out(hak, fmtout, "%.*js", hak->inttostr.xbuf.len, hak->inttostr.xbuf.ptr) <= -1) return -1;
			break;
		}

		case HAK_BRAND_FPDEC:
		{
			hak_oop_fpdec_t f = (hak_oop_fpdec_t)obj;
			hak_ooi_t scale;

			scale = HAK_OOP_TO_SMOOI(f->scale);

			if (f->value == HAK_SMOOI_TO_OOP(0))
			{
				if (scale == 0)
				{
					if (hak_bfmt_out(hak, fmtout, "0.") <= -1) return -1;
				}
				else
				{
					if (hak_bfmt_out(hak, fmtout, "0.%0*d", scale, 0) <= -1) return -1;
				}
			}
			else
			{
				hak_oop_t tmp;
				hak_oow_t len, adj;

				tmp = hak_inttostr(hak, f->value, 10 | HAK_INTTOSTR_NONEWOBJ);
				if (!tmp) return -1;

				adj = (hak->inttostr.xbuf.ptr[0] == '-');
				len = hak->inttostr.xbuf.len - adj;

				if (len <= scale)
				{
					if (scale == len)
					{
						if (hak_bfmt_out(hak, fmtout, "%.*js0.%.*js",
							adj, hak->inttostr.xbuf.ptr,
							len, &hak->inttostr.xbuf.ptr[adj]) <= -1) return -1;
					}
					else
					{
						if (hak_bfmt_out(hak, fmtout, "%.*js0.%0*d%.*js",
							adj, hak->inttostr.xbuf.ptr,
							scale - len, 0,
							len, &hak->inttostr.xbuf.ptr[adj]) <= -1) return -1;
					}
				}
				else
				{
					hak_ooi_t ndigits;
					ndigits = hak->inttostr.xbuf.len - scale;
					if (hak_bfmt_out(hak, fmtout, "%.*js.%.*js", ndigits, hak->inttostr.xbuf.ptr, scale, &hak->inttostr.xbuf.ptr[ndigits]) <= -1) return -1;
				}
			}
			break;
		}

#if 0
		case HAK_BRAND_REAL:
		{
			qse_char_t buf[256];
			hak->prm.sprintf (
				hak->prm.ctx,
				buf, HAK_COUNTOF(buf),
				HAK_T("%Lf"),
			#ifdef __MINGW32__
				(double)HAK_RVAL(obj)
			#else
				(long double)HAK_RVAL(obj)
			#endif
			);

			OUTPUT_STR(hak, buf);
			break;
		}
#endif

		case HAK_BRAND_SYMBOL:
			/* Any needs for special action if SYNT(obj) is true?
			 * I simply treat the syntax symbol as a normal symbol
			 * for printing currently. */
			if (print_symbol(hak, fmtout, HAK_OBJ_GET_CHAR_SLOT(obj), HAK_OBJ_GET_SIZE(obj), json) <= -1) return -1;
			break;

		case HAK_BRAND_STRING:
		{
			hak_ooch_t ch;
			hak_oow_t i;
			int escape = 0;

			for (i = 0; i < HAK_OBJ_GET_SIZE(obj); i++)
			{
				ch = ((hak_oop_char_t)obj)->slot[i];
				if (ch < ' ' || ch == '\"' || ch == '\\')
				{
					escape = 1;
					break;
				}
			}

			if (escape)
			{
				if (hak_bfmt_out(hak, fmtout, "\"") <= -1) return -1;
				for (i = 0; i < HAK_OBJ_GET_SIZE(obj); i++)
				{
					ch = ((hak_oop_char_t)obj)->slot[i];
					if (print_single_char(hak, fmtout, ch, json) <= -1) return -1;
				}
				if (hak_bfmt_out(hak, fmtout, "\"") <= -1) return -1;
			}
			else
			{
				if (hak_bfmt_out(hak, fmtout, "\"%.*js\"", HAK_OBJ_GET_SIZE(obj), HAK_OBJ_GET_CHAR_SLOT(obj)) <= -1) return -1;
			}
			break;
		}

		case HAK_BRAND_BYTE_STRING:
		{
			hak_bch_t ch;
			hak_oow_t i;
			int escape = 0;

			for (i = 0; i < HAK_OBJ_GET_SIZE(obj); i++)
			{
				/* compare unsigned. hak_bch_t is a plain char, and a byte of
				 * 0x80 and above is negative only where char is signed */
				hak_bchu_t chu = ((hak_oop_byte_t)obj)->slot[i];
				if (chu < ' ' || chu >= 0x80 || chu == '\"' || chu == '\\')
				{
					escape = 1;
					break;
				}
			}

			if (escape || json)
			{
				/* JSON has no byte string. it is a string there - b"xy" is
				 * "xy". see print_single_byte_char() for the bytes */
				if (hak_bfmt_out(hak, fmtout, (json? "\"": "b\"")) <= -1) return -1;
				for (i = 0; i < HAK_OBJ_GET_SIZE(obj); i++)
				{
					ch = ((hak_oop_byte_t)obj)->slot[i];
					if (print_single_byte_char(hak, fmtout, ch, json) <= -1) return -1;
				}
				if (hak_bfmt_out(hak, fmtout, "\"") <= -1) return -1;
			}
			else
			{
				if (hak_bfmt_out(hak, fmtout, "b\"%.*hs\"", HAK_OBJ_GET_SIZE(obj), HAK_OBJ_GET_BYTE_SLOT(obj)) <= -1) return -1;
			}
			break;
		}


		case HAK_BRAND_CONS:
		{
			int concode;
			hak_oow_t ncells; /* distinct cells left if the chain loops. HAK_TYPE_MAX otherwise */

			/* this part is to print a linked list of cells. JSON has no list
			 * other than the array, so a list prints as one - #(1, 2, 3) is
			 * [1,2,3]. the QLIST entry of the tables holds the brackets.
			 * JSON has no pair either. the tail of a dotted list prints as
			 * the last item - #(1, 2 . 3) is [1,2,3] too, and the two cannot
			 * be told apart in JSON. */

			concode = HAK_OBJ_GET_FLAGS_CONCODE(obj);
			if (hak_bfmt_out(hak, fmtout, opening_parens[json? HAK_CONCODE_QLIST: concode][json]) <= -1) return -1;
			cur = obj;
			ncells = count_chain_cells(hak, cur);
			if (ncells == 0) ncells = HAK_TYPE_MAX(hak_oow_t);

			/* TODO: for ALIST, print := after the first element */
			do
			{
				int x;

				/* Push what to print next on to the stack
				 * the variable p is */
				ps.type = PRINT_STACK_CONS;
				ps.obj = HAK_CONS_CDR(cur);
				ps.idx = concode; /* this is not an index but use this field to restore concode */
				ps.idx2 = (ncells == HAK_TYPE_MAX(hak_oow_t))? ncells: (ncells - 1);
				ps.container = cur;
				x = push(hak, &ps);
				if (x <= -1) return -1;

				obj = HAK_CONS_CAR(cur);
				/* Jump to the 'next' label so that the object
				 * pointed to by 'obj' is printed. Once it
				 * ends, a jump back to the 'resume' label
				 * is made at the at of this function. */
				goto next;

			resume_cons:
				HAK_ASSERT(hak, ps.type == PRINT_STACK_CONS);
				cur = ps.obj; /* Get back the CDR pushed */
				concode = ps.idx; /* restore the concode */
				ncells = ps.idx2;
				if (HAK_IS_NIL(hak,cur))
				{
					/* The CDR part points to a NIL object, which
					 * indicates the end of a list. break the loop */
					break;
				}
				if (!HAK_OOP_IS_POINTER(cur) || HAK_OBJ_GET_CLASS(cur) != (hak_oop_t)hak->c_cons)
				{
					/* The CDR part does not point to a pair. */
					if (hak_bfmt_out(hak, fmtout, (json? ",": " . ")) <= -1) return -1;

					/* Push NIL so that the HAK_IS_NIL(hak,p) test in
					 * the 'if' statement above breaks the loop
					 * after the jump is maded back to the 'resume'
					 * label. */
					ps.type = PRINT_STACK_CONS;
					ps.obj = hak->_nil;
					x = push(hak, &ps);
					if (x <= -1) return -1;

					/* Make a jump to 'next' to print the CDR part */
					obj = cur;
					goto next;
				}

				if (ncells == 0 || is_open(hak, cur))
				{
					/* the cdr leads back to a cell printed already - of this
					 * chain or of one that contains it */
					if (print_cycle_tail(hak, fmtout, json) <= -1) return -1;
					break;
				}

				/* The CDR part points to a pair. proceed to it. a list that
				 * prints as #( ) takes commas, so the output reads back as the
				 * same list. a code list, as in a {} block, keeps spaces */
				if (hak_bfmt_out(hak, fmtout, breakers[(concode == HAK_CONCODE_XLIST || concode == HAK_CONCODE_QLIST)? 1: 0][json]) <= -1) return -1;
			}
			while (1);

			if (hak_bfmt_out(hak, fmtout, closing_parens[json? HAK_CONCODE_QLIST: concode][json]) <= -1) return -1;
			break;
		}

		case HAK_BRAND_ARRAY:
		{
			hak_oow_t arridx;

			if (hak_bfmt_out(hak, fmtout, opening_parens[HAK_CONCODE_ARRAY][json]) <= -1) return -1;

			if (HAK_OBJ_GET_SIZE(obj) <= 0)
			{
				if (hak_bfmt_out(hak, fmtout, closing_parens[HAK_CONCODE_ARRAY][json]) <= -1) return -1;
				break;
			}
			arridx = 0;
			ps.type = PRINT_STACK_ARRAY;

			do
			{
				int x;

				/* Push what to print next on to the stack */
				ps.idx = arridx + 1;
				if (ps.idx >= HAK_OBJ_GET_SIZE(obj))
				{
					ps.type = PRINT_STACK_ARRAY_END;
				}
				else
				{
					HAK_ASSERT(hak, ps.type == PRINT_STACK_ARRAY);
					ps.obj = obj;
				}
				ps.container = obj;

				x = push(hak, &ps);
				if (x <= -1) return -1;

				obj = ((hak_oop_oop_t)obj)->slot[arridx];
				if (arridx > 0)
				{
					if (hak_bfmt_out(hak, fmtout, breakers[1][json]) <= -1) return -1;
				}
				/* Jump to the 'next' label so that the object
				 * pointed to by 'obj' is printed. Once it
				 * ends, a jump back to the 'resume' label
				 * is made at the end of this function. */
				goto next;

			resume_array:
				HAK_ASSERT(hak, ps.type == PRINT_STACK_ARRAY);
				arridx = ps.idx;
				obj = ps.obj;
			}
			while (1);
			break;
		}

		case HAK_BRAND_INTERVAL:
		{
			/* print the notation back - ( from MARKER to [ .. step ] ).
			 * the marker is kept as written, and a step of one is left out
			 * just as it is in the source. */
			static const hak_bch_t* markers[] = { " ..< ", " ..<= ", " ..> ", " ..>= " };
			hak_oop_interval_t iv = (hak_oop_interval_t)obj;
			hak_oow_t ividx, nslots;
			int mk;

			mk = HAK_OOP_TO_SMOOI(iv->kind);
			if (mk < 0 || mk >= (int)HAK_COUNTOF(markers)) mk = 0;
			nslots = (iv->step == HAK_SMOOI_TO_OOP(1))? 2: 3;

			if (hak_bfmt_out(hak, fmtout, "(") <= -1) return -1;

			ividx = 0;
			ps.type = PRINT_STACK_INTERVAL;

			do
			{
				int x;

				ps.idx = ividx + 1;
				if (ps.idx >= nslots) ps.type = PRINT_STACK_INTERVAL_END;
				else ps.obj = obj;
				ps.container = obj;

				x = push(hak, &ps);
				if (x <= -1) return -1;

				if (ividx == 1)
				{
					if (hak_bfmt_out(hak, fmtout, markers[mk]) <= -1) return -1;
				}
				else if (ividx > 1)
				{
					if (hak_bfmt_out(hak, fmtout, " .. ") <= -1) return -1;
				}

				obj = (ividx == 0)? iv->from: ((ividx == 1)? iv->to: iv->step);
				goto next;

			resume_interval:
				HAK_ASSERT(hak, ps.type == PRINT_STACK_INTERVAL);
				ividx = ps.idx;
				obj = ps.obj;
				iv = (hak_oop_interval_t)obj;
			}
			while (1);
			break;
		}

		case HAK_BRAND_LIST:
		{
			/* #l[1, 2, 3] - the elements are the cars of the chain the
			 * List holds. the chain is proper, so no tail is printed */
			hak_oop_t cell, lst;
			hak_oow_t ncells; /* as in the chain above */

			if (hak_bfmt_out(hak, fmtout, opening_parens[HAK_CONCODE_LIST][json]) <= -1) return -1;

			cell = ((hak_oop_list_t)obj)->first;
			if (!HAK_IS_CONS(hak, cell))
			{
				if (hak_bfmt_out(hak, fmtout, closing_parens[HAK_CONCODE_LIST][json]) <= -1) return -1;
				break;
			}
			lst = obj;
			ncells = count_chain_cells(hak, cell);
			if (ncells == 0) ncells = HAK_TYPE_MAX(hak_oow_t);

			do
			{
				int x;

				/* push what comes after this element - the next cell,
				 * or the closing bracket after the last one */
				if (HAK_IS_CONS(hak, HAK_CONS_CDR(cell)))
				{
					ps.type = PRINT_STACK_LIST;
					ps.obj = HAK_CONS_CDR(cell);
				}
				else
				{
					ps.type = PRINT_STACK_LIST_END;
				}
				ps.idx2 = (ncells == HAK_TYPE_MAX(hak_oow_t))? ncells: (ncells - 1);
				ps.obj2 = lst;
				ps.container = lst;
				x = push(hak, &ps);
				if (x <= -1) return -1;

				obj = HAK_CONS_CAR(cell);
				goto next;

			resume_list:
				HAK_ASSERT(hak, ps.type == PRINT_STACK_LIST);
				cell = ps.obj;
				ncells = ps.idx2;
				lst = ps.obj2;
				if (ncells == 0 || is_open(hak, cell))
				{
					/* the chain of the List loops back */
					if (print_cycle_tail(hak, fmtout, json) <= -1) return -1;
					if (hak_bfmt_out(hak, fmtout, closing_parens[HAK_CONCODE_LIST][json]) <= -1) return -1;
					break;
				}
				if (hak_bfmt_out(hak, fmtout, breakers[1][json]) <= -1) return -1;
			}
			while (1);
			break;
		}

		case HAK_BRAND_BYTE_ARRAY:
		{
			hak_oow_t i;
			if (hak_bfmt_out(hak, fmtout, opening_parens[HAK_CONCODE_BYTEARRAY][json]) <= -1) return -1;
			if (HAK_OBJ_GET_SIZE(obj) > 0)
			{
				if (hak_bfmt_out(hak, fmtout, "%d", ((hak_oop_byte_t)obj)->slot[0]) <= -1) return -1;
				for (i = 1; i < HAK_OBJ_GET_SIZE(obj); i++)
				{
					if (hak_bfmt_out(hak, fmtout, "%hs%d", breakers[1][json], ((hak_oop_byte_t)obj)->slot[i]) <= -1) return -1;
				}
			}
			if (hak_bfmt_out(hak, fmtout, closing_parens[HAK_CONCODE_BYTEARRAY][json]) <= -1) return -1;
			break;
		}

		case HAK_BRAND_CHARACTER_ARRAY:
		{
			hak_oow_t i;
			if (hak_bfmt_out(hak, fmtout, opening_parens[HAK_CONCODE_CHARARRAY][json]) <= -1) return -1;
			if (HAK_OBJ_GET_SIZE(obj) > 0)
			{
				if (print_char_literal(hak, fmtout, ((hak_oop_char_t)obj)->slot[0], json) <= -1) return -1;
				for (i = 1; i < HAK_OBJ_GET_SIZE(obj); i++)
				{
					if (hak_bfmt_out(hak, fmtout, breakers[1][json]) <= -1 ||
					    print_char_literal(hak, fmtout, ((hak_oop_char_t)obj)->slot[i], json) <= -1) return -1;
				}
			}
			if (hak_bfmt_out(hak, fmtout, closing_parens[HAK_CONCODE_CHARARRAY][json]) <= -1) return -1;
			break;
		}

		case HAK_BRAND_DIC:
		{
			hak_oow_t bucidx, bucsize, buctally;
			hak_oop_dic_t dic;

			if (hak_bfmt_out(hak, fmtout, opening_parens[HAK_CONCODE_DIC][json]) <= -1) return -1;

			dic = (hak_oop_dic_t)obj;
			HAK_ASSERT(hak, HAK_OOP_IS_SMOOI(dic->tally));
			if (HAK_OOP_TO_SMOOI(dic->tally) <= 0)
			{
				if (hak_bfmt_out(hak, fmtout, closing_parens[HAK_CONCODE_DIC][json]) <= -1) return -1;
				break;
			}
			bucidx = 0;
			bucsize = HAK_OBJ_GET_SIZE(dic->bucket);
			buctally = 0;
			ps.type = PRINT_STACK_DIC;
			ps.obj2 = (hak_oop_t)dic;
			ps.container = (hak_oop_t)dic;

			do
			{
				int x;

				if ((buctally & 1) == 0)
				{
					while (bucidx < bucsize)
					{
						/* skip an unoccupied slot in the bucket array */
						obj = dic->bucket->slot[bucidx];
						if (!HAK_IS_NIL(hak,obj)) break;
						bucidx++;
					}

					if (bucidx >= bucsize)
					{
						/* done. scanned the entire bucket */
						if (hak_bfmt_out(hak, fmtout, closing_parens[HAK_CONCODE_DIC][json]) <= -1) return -1;
						break;
					}

					ps.idx = bucidx; /* no increment yet */
					HAK_ASSERT(hak, ps.idx < bucsize);
					HAK_ASSERT(hak, ps.type == PRINT_STACK_DIC);

					ps.obj = dic->bucket->slot[ps.idx];
					ps.idx2 = buctally + 1;

					x = push(hak, &ps);
					if (x <= -1) return -1;

					HAK_ASSERT(hak, HAK_IS_CONS(hak,obj));
					obj = HAK_CONS_CAR(obj);
				}
				else
				{
					/* Push what to print next on to the stack */
					ps.idx = bucidx + 1;
					if (ps.idx >= bucsize)
					{
						ps.type = PRINT_STACK_DIC_END;
					}
					else
					{
						HAK_ASSERT(hak, ps.type == PRINT_STACK_DIC);
						ps.obj = dic->bucket->slot[ps.idx];
					}
					ps.idx2 = buctally + 1;

					x = push(hak, &ps);
					if (x <= -1) return -1;

					HAK_ASSERT(hak, HAK_IS_CONS(hak,obj));
					obj = HAK_CONS_CDR(obj);
				}

				if (buctally > 0)
				{
					if (hak_bfmt_out(hak, fmtout, breakers[(buctally & 1)? 2: 1][json]) <= -1) return -1;
				}

				if (json && (buctally & 1) == 0 && !prints_as_json_string(hak, obj))
				{
					/* a JSON object key must be a string. print the key into
					 * one - #{1: 2} is {"1":2}. the entry pushed above
					 * resumes the dictionary after it. */
					if (print_json_key(hak, fmtout, obj) <= -1) return -1;
					goto done;
				}

				/* Jump to the 'next' label so that the object
				 * pointed to by 'obj' is printed. Once it
				 * ends, a jump back to the 'resume' label
				 * is made at the end of this function. */
				goto next;

			resume_dic:
				HAK_ASSERT(hak, ps.type == PRINT_STACK_DIC);
				bucidx = ps.idx;
				buctally = ps.idx2;
				obj = ps.obj;
				dic = (hak_oop_dic_t)ps.obj2;
				bucsize = HAK_OBJ_GET_SIZE(dic->bucket);
			}
			while (1);

			break;
		}

		case HAK_BRAND_PRIM:
			word_index = WORD_PRIM;
			goto print_word;

		case HAK_BRAND_FUNCTION:
			word_index = WORD_FUNCTION;
			goto print_word;

		case HAK_BRAND_BLOCK:
			word_index = WORD_BLOCK;
			goto print_word;

		case HAK_BRAND_CONTEXT:
			word_index = WORD_CONTEXT;
			goto print_word;

		case HAK_BRAND_PROCESS:
			word_index = WORD_PROCESS;
			goto print_word;

		case HAK_BRAND_PROCESS_SCHEDULER:
			word_index = WORD_PROCESS_SCHEDULER;
			goto print_word;

		case HAK_BRAND_SEMAPHORE:
			word_index = WORD_SEMAPHORE;
			goto print_word;

		case HAK_BRAND_SEMAPHORE_GROUP:
			word_index = WORD_SEMAPHORE_GROUP;
			goto print_word;

		case HAK_BRAND_CLASS:
		{
			hak_oop_class_t _class = (hak_oop_class_t)obj;
			if (HAK_IS_NIL(hak, _class->name))
			{
				word_index = WORD_CLASS;
				goto print_word;
			}
			HAK_ASSERT(hak, HAK_IS_SYMBOL(hak, _class->name));
			if (hak_bfmt_out(hak, fmtout, "%.*js", HAK_OBJ_GET_SIZE(_class->name), HAK_OBJ_GET_CHAR_SLOT(_class->name)) <= -1) return -1;
			break;
		}

		case HAK_BRAND_INSTANCE:
		case 0: /* TODO: not set? verify this */
		{
			hak_oop_class_t _class = (hak_oop_class_t)HAK_CLASSOF(hak, obj);
			HAK_ASSERT(hak, HAK_IS_CLASS(hak, _class));
			if (HAK_IS_NIL(hak, _class->name))
			{
				word_index = WORD_INSTANCE;
				goto print_word;
			}
			HAK_ASSERT(hak, HAK_IS_SYMBOL(hak, _class->name));
			if (hak_bfmt_out(hak, fmtout, "#INSTANCE OF %.*js", HAK_OBJ_GET_SIZE(_class->name), HAK_OBJ_GET_CHAR_SLOT(_class->name)) <= -1) return -1;
			break;
		}

		default:
			HAK_DEBUG3(hak, "Internal error - unknown object brand %d at %s:%d\n", (int)brand, __FILE__, __LINE__);
			HAK_ASSERT(hak, "Unknown object brand" == HAK_NULL);
			hak_seterrbfmt(hak, HAK_EINTERN, "unknown object brand %d", (int)brand);
			return -1;

		print_word:
			if (hak_bfmt_out(hak, fmtout, "%.*js", word[word_index].len, word[word_index].ptr) <= -1) return -1;
			break;
	}

done:
	/* if the printing stack has more than this call began with, we still
	 * got more to print */
	while (hak->p.s.size > stack_base)
	{
		pop(hak, &ps);
		switch (ps.type)
		{
			case PRINT_STACK_CONS:
				goto resume_cons;

			case PRINT_STACK_ARRAY:
				goto resume_array;

			case PRINT_STACK_ARRAY_END:
				if (hak_bfmt_out(hak, fmtout, closing_parens[HAK_CONCODE_ARRAY][json]) <= -1) return -1;
				break;

			case PRINT_STACK_INTERVAL:
				goto resume_interval;

			case PRINT_STACK_INTERVAL_END:
				if (hak_bfmt_out(hak, fmtout, ")") <= -1) return -1;
				break;

			case PRINT_STACK_DIC:
				goto resume_dic;

			case PRINT_STACK_DIC_END:
				if (hak_bfmt_out(hak, fmtout, closing_parens[HAK_CONCODE_DIC][json]) <= -1) return -1;
				break;

			case PRINT_STACK_LIST:
				goto resume_list;

			case PRINT_STACK_LIST_END:
				if (hak_bfmt_out(hak, fmtout, closing_parens[HAK_CONCODE_LIST][json]) <= -1) return -1;
				break;

			default:
				HAK_DEBUG3(hak, "Internal error - unknown print stack type %d at %s:%d\n", (int)ps.type, __FILE__, __LINE__);
				hak_seterrbfmt(hak, HAK_EINTERN, "internal error - unknown print stack type %d", (int)ps.type);
				return -1;
		}
	}
	return 0;
}

int hak_fmt_object (hak_t* hak, hak_fmtout_t* fmtout, hak_oop_t obj)
{
	hak_oow_t stack_base;
	int n;

	stack_base = hak->p.s.size;
	n = fmt_object(hak, fmtout, obj, stack_base);

	/* drop what a failed call left on the printing stack. the next call
	 * would pop it as its own otherwise */
	if (n <= -1) hak->p.s.size = stack_base;
	return n;
}

/* ------------------------------------------------------------------------- */

/* a string, a symbol and a character already print as JSON strings. the
 * brand decides it, as it decides the printing in fmt_object() */
static int prints_as_json_string (hak_t* hak, hak_oop_t obj)
{
	int brand;
	brand = HAK_OOP_TO_SMOOI(((hak_oop_class_t)HAK_CLASSOF(hak, obj))->ibrand);
	return brand == HAK_BRAND_STRING || brand == HAK_BRAND_SYMBOL || brand == HAK_BRAND_CHARACTER;
}

/* the output of a JSON object key that is not a string. the key prints into
 * a string, so the double quote and the backslash in its JSON text must be
 * escaped - #{#["a"]: 1} is {"[\"a\"]":1}. fmtout->ctx is the real output.
 * this writes to it directly and keeps its count, which fmt_outv() would do
 * for an ordinary write. */
static int json_key_bcs (hak_t* hak, hak_fmtout_t* fmtout, const hak_bch_t* ptr, hak_oow_t len)
{
	static hak_bch_t bslash = '\\';
	hak_fmtout_t* out = (hak_fmtout_t*)fmtout->ctx;
	hak_oow_t i, start = 0;
	int n;

	for (i = 0; i < len; i++)
	{
		if (ptr[i] != '\"' && ptr[i] != '\\') continue;

		if (i > start)
		{
			if ((n = out->putbchars(hak, out, &ptr[start], i - start)) <= 0) return n;
			out->count += i - start;
		}
		if ((n = out->putbchars(hak, out, &bslash, 1)) <= 0) return n;
		out->count++;
		start = i; /* the quote or the backslash goes with the next run */
	}

	if (len > start)
	{
		if ((n = out->putbchars(hak, out, &ptr[start], len - start)) <= 0) return n;
		out->count += len - start;
	}
	return 1;
}

static int json_key_ucs (hak_t* hak, hak_fmtout_t* fmtout, const hak_uch_t* ptr, hak_oow_t len)
{
	static hak_uch_t bslash = '\\';
	hak_fmtout_t* out = (hak_fmtout_t*)fmtout->ctx;
	hak_oow_t i, start = 0;
	int n;

	for (i = 0; i < len; i++)
	{
		if (ptr[i] != '\"' && ptr[i] != '\\') continue;

		if (i > start)
		{
			if ((n = out->putuchars(hak, out, &ptr[start], i - start)) <= 0) return n;
			out->count += i - start;
		}
		if ((n = out->putuchars(hak, out, &bslash, 1)) <= 0) return n;
		out->count++;
		start = i;
	}

	if (len > start)
	{
		if ((n = out->putuchars(hak, out, &ptr[start], len - start)) <= 0) return n;
		out->count += len - start;
	}
	return 1;
}

/* print a key as a JSON string. the key prints in JSON as usual, through
 * the escaping output above, and the quotes go around it - 1 is "1", nil is
 * "null" and #[1, 2] is "[1,2]". JavaScript and Python turn a number key into
 * a string the same way. a key that holds a dictionary with such a key nests
 * the escaping, as JSON needs. */
static int print_json_key (hak_t* hak, hak_fmtout_t* fmtout, hak_oop_t key)
{
	hak_fmtout_t kfo;

	kfo = *fmtout;
	kfo.count = 0;
	kfo.putbchars = json_key_bcs;
	kfo.putuchars = json_key_ucs;
	kfo.ctx = fmtout;

	if (hak_bfmt_out(hak, fmtout, "\"") <= -1) return -1;
	if (hak_fmt_object(hak, &kfo, key) <= -1) return -1;
	return hak_bfmt_out(hak, fmtout, "\"");
}

#if 0
int hak_outfmtobj (hak_t* hak, hak_bitmask_t mask, hak_oop_t obj, hak_outbfmt_t outbfmt)
{
	int n;

	/* the printer stack must be empty. buggy if not. */
	HAK_ASSERT(hak, hak->p.s.size == 0);

	hak->p.e = obj; /* remember the head of the object to print */
	n = hak_proutbfmt(hak, mask, obj);
	hak->p.e = hak->_nil; /* reset what's remembered */

	/* clear the printing stack if an error has occurred for GC not to keep
	 * the objects in the stack */
	if (n <= -1) hak->p.s.size = 0;

	/* the printer stack must get empty when done. buggy if not */
	HAK_ASSERT(hak, hak->p.s.size == 0);

	return n;
}
#endif

int hak_print (hak_t* hak, hak_oop_t obj)
{
	HAK_ASSERT(hak, hak->io.udo_wrtr != HAK_NULL);
	/*return hak_outfmtobj(hak, HAK_LOG_APP | HAK_LOG_FATAL, obj);*/
	return hak_prbfmt(hak, "%O", obj);
}

void hak_dumpcnode (hak_t* hak, hak_cnode_t* cnode, int newline)
{
	int t;

	/* TODO: this is incomplete function. make it complete */
	if (cnode)
	{
		t = HAK_CNODE_GET_TYPE(cnode);
		switch (t)
		{
			case HAK_CNODE_CHARLIT:
			case HAK_CNODE_BCHRLIT:
			case HAK_CNODE_SYMBOL:
			case HAK_CNODE_DSYMBOL:
			case HAK_CNODE_RSYMBOL:
			case HAK_CNODE_STRLIT:
			case HAK_CNODE_BSTRLIT:
			case HAK_CNODE_SYMLIT:
			case HAK_CNODE_NUMLIT:
			case HAK_CNODE_RADNUMLIT:
			case HAK_CNODE_FPDECLIT:
			case HAK_CNODE_SMPTRLIT:
			case HAK_CNODE_ERRLIT:

			case HAK_CNODE_NIL:
			case HAK_CNODE_TRUE:
			case HAK_CNODE_FALSE:
			case HAK_CNODE_SELF:
			case HAK_CNODE_SUPER:

			case HAK_CNODE_CLASS:
			case HAK_CNODE_FUN:
			case HAK_CNODE_DO:
			case HAK_CNODE_IF:
			case HAK_CNODE_ELIF:
			case HAK_CNODE_ELSE:
			case HAK_CNODE_THROW:
			case HAK_CNODE_TRY:
			case HAK_CNODE_CATCH:
			case HAK_CNODE_BREAK:
			case HAK_CNODE_CONTINUE:
			case HAK_CNODE_FOR:
			case HAK_CNODE_LOOP:
			case HAK_CNODE_UNTIL:
			case HAK_CNODE_WHILE:
			case HAK_CNODE_RETURN:
			case HAK_CNODE_REVERT:
			case HAK_CNODE_AND:
			case HAK_CNODE_OR:
#if defined(USE_KW_PLUS)
			case HAK_CNODE_PLUS:
#endif
			case HAK_CNODE_SET:
			case HAK_CNODE_SET_R:

			case HAK_CNODE_ELLIPSIS:
			case HAK_CNODE_TRPCOLONS:
			case HAK_CNODE_DBLCOLONS:
			case HAK_CNODE_COLON:
			case HAK_CNODE_RANGE:
				hak_logbfmt(hak, HAK_LOG_FATAL, " %.*js ", HAK_CNODE_GET_TOKLEN(cnode), HAK_CNODE_GET_TOKPTR(cnode));
				break;

			case HAK_CNODE_CONS:
			{
				hak_concode_t cc;

				cc = HAK_CNODE_CONS_CONCODE(cnode);

				if (cc == HAK_CONCODE_DLIST)
					hak_logbfmt(hak, HAK_LOG_FATAL, " $(");
				else
					hak_logbfmt(hak, HAK_LOG_FATAL, " (");
				hak_dumpcnode(hak, HAK_CNODE_CONS_CAR(cnode), 0);

				switch (cc)
				{
					case HAK_CONCODE_ALIST:
						hak_logbfmt(hak, HAK_LOG_FATAL, " := ");
						break;
					case HAK_CONCODE_BLIST:
						hak_logbfmt(hak, HAK_LOG_FATAL, ":");
						break;

					case HAK_CONCODE_PLIST: /* TODO: must do something */
						hak_logbfmt(hak, HAK_LOG_FATAL, " -> ");
						break;
				}

				hak_dumpcnode(hak, HAK_CNODE_CONS_CDR(cnode),0);
				hak_logbfmt(hak, HAK_LOG_FATAL, ") ");
				break;
			}

			case HAK_CNODE_ELIST:
				hak_logbfmt(hak, HAK_LOG_FATAL, " () ", HAK_CNODE_GET_TOKLEN(cnode), HAK_CNODE_GET_TOKPTR(cnode));
				break;

			case HAK_CNODE_BOUNDMSG:
				/* a receiver bound to a message - print it the way it was written */
				hak_dumpcnode(hak, HAK_CNODE_BOUNDMSG_OBJ(cnode), 0);
				hak_logbfmt(hak, HAK_LOG_FATAL, ":");
				hak_dumpcnode(hak, HAK_CNODE_BOUNDMSG_MSG(cnode), 0);
				break;

			case HAK_CNODE_SHELL:
				hak_logbfmt(hak, HAK_LOG_FATAL, " () ", HAK_CNODE_GET_TOKLEN(cnode), HAK_CNODE_GET_TOKPTR(cnode));
				break;
		}
	}

	if (newline) hak_logbfmt(hak, HAK_LOG_FATAL, "\n");
}


