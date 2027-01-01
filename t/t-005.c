/* hak_ownhnd() refuses a link that would make an ownership loop.
 *
 * hak_closehnd() closes the handles a node owns before the node itself. If a
 * owned b and b owned a, closing either would recurse without end. hak code
 * cannot reach hak_ownhnd() - only C modules call it - so the check is tested
 * here in C rather than in a script.
 *
 * The handles wrap the two ends of a pipe and a duplicate of one end. Nothing
 * is read or written; the test is only about the ownership links and about
 * hak_closehnd() closing what a node owns. */

#include <hak.h>
#include <hak-hnd.h>
#include "tap.h"

#if !defined(_WIN32)
#include <unistd.h>
#endif

int main (int argc, char* argv[])
{
#if defined(_WIN32)
	skip_all("needs pipe() and dup()");
	return exit_status();
#else
	hak_t* hak;
	hak_hnd_t* a;
	hak_hnd_t* b;
	hak_hnd_t* c;
	hak_ooi_t aid, cid;
	int fds[2], fd3;

	no_plan();

	hak = hak_openstd(0, HAK_NULL);
	OK (hak != HAK_NULL, "instantiation");
	if (!hak) return exit_status();

	OK (pipe(fds) == 0, "pipe");
	fd3 = dup(fds[0]);
	OK (fd3 >= 0, "dup");

	a = hak_wrapfd(hak, fds[0], 0, 0);
	b = hak_wrapfd(hak, fds[1], 0, 0);
	c = hak_wrapfd(hak, fd3, 0, 0);
	OK (a && b && c, "three handles wrapped");
	if (!a || !b || !c) { hak_close(hak); return exit_status(); }
	aid = a->id;
	cid = c->id;

	/* a handle cannot own itself */
	OK (hak_ownhnd(hak, a, a) == -1, "a handle cannot own itself");
	OK (a->owner_id == -1, "...and a is left unowned");

	/* a direct loop: b is owned by a, so a cannot be owned by b */
	OK (hak_ownhnd(hak, b, a) == 0, "b can be owned by a");
	OK (hak_ownhnd(hak, a, b) == -1, "a cannot be owned by b, which a owns");
	OK (a->owner_id == -1, "...and a is left unowned");
	printf("# %s\n", hak_geterrbmsg(hak));

	/* a longer loop: c is owned by b, which is owned by a */
	OK (hak_ownhnd(hak, c, b) == 0, "c can be owned by b");
	OK (hak_ownhnd(hak, a, c) == -1, "a cannot be owned by c, two links down from a");
	OK (a->owner_id == -1, "...and a is left unowned");

	/* taking a link away makes room again */
	OK (hak_ownhnd(hak, b, HAK_NULL) == 0, "b can be released from a");
	OK (b->owner_id == -1, "...and b is unowned");
	OK (hak_ownhnd(hak, a, b) == 0, "a can now be owned by b");

	/* closing b closes what it owns, a and c, without looping */
	hak_closehnd(hak, b);
	OK (hak_gethnd(hak, aid, HAK_HND_TYPE_ALL_FD) == HAK_NULL, "closing b closed a, which b owned");
	OK (hak_gethnd(hak, cid, HAK_HND_TYPE_ALL_FD) == HAK_NULL, "...and c");

	hak_close(hak);
	return exit_status();
#endif
}
