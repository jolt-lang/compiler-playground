#include <stdint.h>
#include <time.h>

static int64_t local_offset_at(time_t instant) {
    struct tm local;
    return localtime_r(&instant, &local) ? local.tm_gmtoff : 0;
}

// Wall seconds encode the DOS calendar fields as if they were UTC.
// For a DST overlap or gap, OpenJDK uses the offset before the transition.
int64_t jolt_zip_local_epoch_seconds(int64_t wall_seconds) {
    const int64_t day = 86400;
    int64_t before = local_offset_at(wall_seconds - day);
    int64_t after = local_offset_at(wall_seconds + day);
    int64_t first = wall_seconds - before;
    if (before == after || local_offset_at(first) == before) return first;

    int64_t second = wall_seconds - after;
    return local_offset_at(second) == after ? second : first;
}
