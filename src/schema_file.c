#define _XOPEN_SOURCE 700
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>

/* Resolve symlinks before checking containment. A blank directory is
   reserved for the root file explicitly named by the caller. */
int schema_canonical_file(const char *path, const char *directory, char *out, int capacity)
{
    char *file = realpath(path, NULL);
    char *root = NULL;
    struct stat info;
    int length = 0;

    if (!file || strlen(file) > (size_t)capacity) goto done;
    if (*directory) {
        root = realpath(directory, NULL);
        if (!root || stat(root, &info) || !S_ISDIR(info.st_mode)) goto done;
        size_t n = strlen(root);
        if (strncmp(file, root, n) || (n > 1 && file[n] != '/')) goto done;
    }
    if (stat(file, &info) || !S_ISREG(info.st_mode)) goto done;
    length = (int)strlen(file);
    memcpy(out, file, length);
done:
    free(root);
    free(file);
    return length;
}
