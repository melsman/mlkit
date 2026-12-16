/* Exercise the old-generation root scan for references and mutable records. */
#include <assert.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include "Region.h"
#include "GC.h"
#include "Tagging.h"
#include "Exception.h"

static size_t static_data;
size_t *data_begin_addr = &static_data;
size_t *data_end_addr = &static_data;
Exception *exn_INTERRUPT, *exn_OVERFLOW;
void raise_exn(Context ctx, uintptr_t exn) { (void)ctx; (void)exn; abort(); }

/* One live register in the Arm64 root snapshot. */
static uintptr_t *minor_gc(Context ctx, uintptr_t *root)
{
  uintptr_t sentinel[] = {UINTPTR_MAX, 0, 0};
  uintptr_t incoming[] = {0, (uintptr_t)(sentinel + 3)};
  uintptr_t snapshot[44] = {0};
  snapshot[43] = (uintptr_t)incoming;
  snapshot[31] = (uintptr_t)root;
  major_p = 0;
  gc(ctx, (uintptr_t **)snapshot, 1);
  return (uintptr_t *)snapshot[31];
}

static uintptr_t *cell(Region r, int record)
{
  /* Both representations have their mutable field at offset one. */
  uintptr_t *p = record ? alloc(r, 2) : alloc(r, 1) - 1;
  if (record) p[0] = val_tag_record(1);
  p[1] = convertIntToML(0);
  return p;
}

static int check_promotion(Context ctx, int record)
{
  Ro cells, pairs;
  Region r = record ? allocateArrayRegion(ctx, &cells, 0)
                    : allocateRefRegion(ctx, &cells, 0);
  Region p = allocatePairRegion(ctx, &pairs, 0);

  /* Age the outer cell twice and the inner cell once. */
  uintptr_t *outer = minor_gc(ctx, cell(r, record));
  outer[1] = (uintptr_t)cell(r, record);
  outer = minor_gc(ctx, outer);
  uintptr_t *inner = (uintptr_t *)outer[1];

  /* Scanning outer promotes inner. Its fresh pair must remain shared
   * with the register root, even when inner joins the page being scanned. */
  uintptr_t *pair = alloc(p, 2) - 1;
  pair[1] = convertIntToML(3);
  pair[2] = convertIntToML(4);
  inner[1] = (uintptr_t)pair;
  pair = minor_gc(ctx, pair);
  inner = (uintptr_t *)outer[1];
  int ok = inner[1] == (uintptr_t)pair &&
           pair[1] == convertIntToML(3) && pair[2] == convertIntToML(4);
  if (!ok)
    fprintf(stderr, "%s promotion corrupted the shared pair\n",
            record ? "mutable record" : "reference");
  deallocateRegion(ctx);
  deallocateRegion(ctx);
  return ok;
}

void code(Context ctx)
{
  int refs_ok = check_promotion(ctx, 0);
  int records_ok = check_promotion(ctx, 1);
  if (!refs_ok || !records_ok) exit(1);

  Ro records, contents;
  Region r = allocateArrayRegion(ctx, &records, 0);
  Region c = allocateRegion(ctx, &contents, 0);
  uintptr_t *child = alloc(c, 2);
  child[0] = val_tag_record(1);
  child[1] = convertIntToML(17);
  uintptr_t *record = alloc(r, 4);
  record[0] = gen_record_tag(3, 2, 0, 6);
  record[1] = 0x1000; /* Invalid pointers: scanning the prefix must fail. */
  record[2] = 0x2000;
  record[3] = (uintptr_t)child;

  record = minor_gc(ctx, record);
  assert(record[1] == 0x1000 && record[2] == 0x2000);
  assert(((uintptr_t *)record[3])[1] == convertIntToML(17));

  child = alloc(c, 2);
  child[0] = val_tag_record(1);
  child[1] = convertIntToML(42);
  record[3] = (uintptr_t)child;
  record = minor_gc(ctx, record);
  assert(record[1] == 0x1000 && record[2] == 0x2000);
  assert(record[3] != (uintptr_t)child);
  assert(((uintptr_t *)record[3])[1] == convertIntToML(42));
  puts("mutable record old-to-young GC scan passed");
  exit(0);
}
