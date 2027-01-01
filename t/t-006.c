/* hak_walkdic() pushes the dictionary as a volatile root for the walk. It must
 * pop it on every way out, including the one taken when the walker fails.
 *
 * It used to return early on a failing walker without popping, leaving one
 * stale entry on hak->volat_stack per failed walk. That stack holds 256
 * entries, so enough failed walks ran past it. No hak code can make the
 * walker in mod/dic.c fail, so the path is tested here in C with a walker of
 * its own. */

#include <hak.h>
#include "tap.h"

static int count_walker (hak_t* hak, hak_oop_dic_t dic, hak_oop_cons_t pair, void* ctx)
{
	(*(int*)ctx)++;
	return 0;
}

static int fail_walker (hak_t* hak, hak_oop_dic_t dic, hak_oop_cons_t pair, void* ctx)
{
	(*(int*)ctx)++;
	return -1;
}

int main (int argc, char* argv[])
{
	hak_t* hak;
	hak_oop_t dic;
	hak_oow_t depth;
	hak_ooi_t i;
	int n, visited, good;

	no_plan();

	hak = hak_openstd(0, HAK_NULL);
	OK (hak != HAK_NULL, "instantiation");
	if (!hak) return exit_status();

	n = hak_ignite(hak, 0);
	OK (n == 0, "ignition");
	if (n != 0) { hak_close(hak); return exit_status(); }

	dic = hak_makedic(hak, 10);
	OK (dic != HAK_NULL, "a dictionary");
	if (!dic) { hak_close(hak); return exit_status(); }

	good = 1;
	for (i = 0; i < 3; i++)
	{
		if (!hak_putatdic(hak, (hak_oop_dic_t)dic, HAK_SMOOI_TO_OOP(i), HAK_SMOOI_TO_OOP(i * 10))) good = 0;
	}
	OK (good, "three pairs put");

	depth = hak->volat_count;

	visited = 0;
	n = hak_walkdic(hak, (hak_oop_dic_t)dic, count_walker, &visited);
	OK (n == 0, "a walk succeeds");
	OK (visited == 3, "...and visits every pair");
	OK (hak->volat_count == depth, "...and leaves no volatile root behind");

	visited = 0;
	n = hak_walkdic(hak, (hak_oop_dic_t)dic, fail_walker, &visited);
	OK (n == -1, "a walk fails when its walker does");
	OK (visited == 1, "...and stops at the first pair");
	OK (hak->volat_count == depth, "...and still leaves no volatile root behind");

	/* more failed walks than the volatile stack has entries */
	good = 1;
	for (i = 0; i < 1000; i++)
	{
		visited = 0;
		if (hak_walkdic(hak, (hak_oop_dic_t)dic, fail_walker, &visited) != -1) good = 0;
	}
	OK (good, "1000 failed walks");
	OK (hak->volat_count == depth, "...leave the volatile stack where it was");

	hak_close(hak);
	return exit_status();
}
