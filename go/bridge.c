#include "bridge.h"

#include "_cgo_export.h"

static int on_progress(double share_done, void* user) { return bartGoProgress(share_done, user); }

bart_progress bart_go_progress(void) { return on_progress; }

static __thread const bart_stop* current = NULL;

const bart_stop* bart_go_set_stop(const bart_stop* stop) {
  const bart_stop* before = current;
  current = stop;
  bart_set_stop(stop);
  return before;
}
