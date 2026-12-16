#include <assert.h>
#include "GCCost.h"

/* Exercise the feedback thresholds without relying on real GC timings. */
static size_t window(GCCost *c, size_t pages, int percent)
{
  clock_t start = c->start;
  for (int i = 1; i <= 4; ++i) {
    clock_t end = start + i * CLOCKS_PER_SEC;
    pages = gc_cost_update(c, pages, 0, end - CLOCKS_PER_SEC * percent / 100, end);
  }
  return pages;
}

int main(void)
{
  GCCost c = {0};
  size_t pages = gc_cost_update(&c, 100, 100, 0, 0);
  assert(window(&c, pages, 6) == 100);
  pages = window(&c, pages, 10);
  assert(pages == 150);
  assert(window(&c, pages, 2) == 150);
  pages = window(&c, pages, 10);
  assert(pages == 200);
  assert(window(&c, pages, 10) == 200);
  assert(window(&c, pages, 1) == 150);

  /* Four expensive collections in under 5 ms do not trigger growth. */
  clock_t tick = CLOCKS_PER_SEC / 1000;
  clock_t now = c.start;
  for (int i = 0; i < 4; ++i) {
    assert(gc_cost_update(&c, 150, 0, now, now + tick) == 150);
    now += tick;
  }
  /* A growing live set discards the partial window and limits shrinkage. */
  pages = gc_cost_update(&c, 150, 140, now, now);
  assert(window(&c, pages, 1) == 140);
  now = c.start;
  for (int i = 0; i < 3; ++i) {
    assert(gc_cost_update(&c, 140, 0, now, now + CLOCKS_PER_SEC) == 140);
    now += CLOCKS_PER_SEC;
  }
  assert(gc_cost_update(&c, 140, 0, (clock_t)-1, (clock_t)-1) == 140);
  assert(window(&c, 140, 10) == 210);

  /* Neither the cap nor a growth step may wrap. */
  size_t large = SIZE_MAX - 1;
  pages = gc_cost_update(&c, large, large, c.start, c.start);
  assert(window(&c, pages, 10) == SIZE_MAX);
  return 0;
}
