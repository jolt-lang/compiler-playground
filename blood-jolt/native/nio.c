#include <errno.h>
#include <fcntl.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

// Option bits match StandardOpenOption's ordinals, with NOFOLLOW_LINKS at bit 10.
int32_t jolt_nio_open_write(const uint8_t *path, size_t len, uint32_t options) {
    enum {
        APPEND = 1u << 2,
        TRUNCATE_EXISTING = 1u << 3,
        CREATE = 1u << 4,
        CREATE_NEW = 1u << 5,
        DELETE_ON_CLOSE = 1u << 6,
        SYNC = 1u << 8,
        DSYNC = 1u << 9,
        NOFOLLOW_LINKS = 1u << 10,
    };

    int flags = O_WRONLY | O_CLOEXEC;
    if (!options || (options & (CREATE | CREATE_NEW))) flags |= O_CREAT;
    if (options & CREATE_NEW) flags |= O_EXCL;
    if (!options || (options & TRUNCATE_EXISTING)) flags |= O_TRUNC;
    if (options & APPEND) flags |= O_APPEND;
    if (options & SYNC) flags |= O_SYNC;
    else if (options & DSYNC) flags |= O_DSYNC;
    if (options & (NOFOLLOW_LINKS | DELETE_ON_CLOSE)) flags |= O_NOFOLLOW;

    if (!len) return -ENOENT;
    if (len == SIZE_MAX || memchr(path, 0, len)) return -EINVAL;
    char *name = malloc(len + 1);
    if (!name) return -ENOMEM;
    memcpy(name, path, len);
    name[len] = 0;

    int fd;
    do {
        fd = open(name, flags, 0666);
    } while (fd < 0 && errno == EINTR);
    int status = fd < 0 ? -errno : fd;
    if (fd >= 0 && (options & DELETE_ON_CLOSE)) (void)unlink(name);
    free(name);
    return status;
}
