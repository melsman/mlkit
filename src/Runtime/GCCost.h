#ifndef MLKIT_GC_COST_H
#define MLKIT_GC_COST_H

#include <stdint.h>
#include <stddef.h>
#include <time.h>

/* The ordinary live-page policy sets a floor. Adjust only the extra
 * headroom, using process CPU time so that waiting for I/O is excluded.
 * Restart the sample when the floor grows: the new budget may suffice. */
typedef struct {
  size_t floor;
  clock_t start;
  double spent;
  unsigned samples;
} GCCost;

static inline size_t
gc_cost_update(GCCost *c, size_t budget, size_t live_budget,
               clock_t enter, clock_t leave)
{
  if (live_budget > c->floor || !c->floor ||
      enter == (clock_t)-1 || leave == (clock_t)-1 ||
      enter < c->start || leave < enter) {
    if (live_budget > c->floor) c->floor = live_budget;
    c->start = leave == (clock_t)-1 ? 0 : leave;
    c->spent = 0;
    c->samples = 0;
    return budget;
  }

  c->spent += (double)leave - enter;
  double elapsed = (double)leave - c->start;
  if (++c->samples < 4 || elapsed < 0.005 * CLOCKS_PER_SEC)
    return budget;

  /* A dead band avoids chasing small changes. Bound the total budget
   * to twice the ordinary high-water mark, even across many GCs. */
  if (c->spent > 0.06 * elapsed) {
    size_t limit = c->floor > SIZE_MAX / 2 ? SIZE_MAX : 2 * c->floor;
    if (budget < limit) {
      size_t step = budget / 2 + budget % 2;
      budget += step < limit - budget ? step : limit - budget;
    }
  } else if (c->spent < 0.02 * elapsed && budget > c->floor) {
    size_t step = budget / 4 + (budget % 4 != 0);
    budget = budget - step > c->floor ? budget - step : c->floor;
  }
  c->start = leave;
  c->spent = 0;
  c->samples = 0;
  return budget;
}
#endif
