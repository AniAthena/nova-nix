/* A file's access control list, given to the file that replaces it: a
 * POSIX.1e list on Linux and an extended one on macOS.  Windows copies a
 * file's list through its handle (nn_winfs.h). */
#ifndef NN_ACCESS_LIST_H
#define NN_ACCESS_LIST_H

/* Give the file at TO the access control list of the file at FROM, in place
 * of one its folder gave it, or no list where FROM has none.  Links are
 * followed.  Returns 1 where the group bits of FROM's mode are the mask of
 * its list, which is so of a list on Linux, and are not what its group may
 * do; 0 otherwise, as on a platform or a file system with no lists; and -1
 * with errno set where a list could not be read or given. */
int nn_access_list_copy(const char *from, const char *to);

#endif
