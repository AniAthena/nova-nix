#include "nn_access_list.h"

#if defined(__linux__)

#include <errno.h>
#include <stdlib.h>
#include <sys/types.h>
#include <sys/xattr.h>

/* The attribute the kernel keeps a file's list as. */
#define NN_LIST_ATTRIBUTE "system.posix_acl_access"

/* Whether a call on a list failed only for want of one: the file has none, or
 * its file system keeps none. */
static int no_list(void) { return errno == ENODATA || errno == ENOTSUP; }

int nn_access_list_copy(const char *from, const char *to) {
  ssize_t size;
  void *list;
  int outcome = -1;
  int reason;

  size = getxattr(from, NN_LIST_ATTRIBUTE, NULL, 0);
  if (size < 0) {
    if (!no_list()) {
      return -1;
    }
    return removexattr(to, NN_LIST_ATTRIBUTE) == 0 || no_list() ? 0 : -1;
  }
  list = malloc(size > 0 ? (size_t)size : 1);
  if (list == NULL) {
    return -1;
  }
  size = getxattr(from, NN_LIST_ATTRIBUTE, list, (size_t)size);
  if (size >= 0) {
    outcome = setxattr(to, NN_LIST_ATTRIBUTE, list, (size_t)size, 0);
  }
  reason = errno;
  free(list);
  errno = reason;
  return outcome == 0 ? 1 : -1;
}

#elif defined(__APPLE__)

#include <errno.h>
#include <fcntl.h>
#include <stddef.h>
#include <sys/types.h>
#include <sys/acl.h>
#include <sys/stat.h>

/* Take the list of the file at PATH away.  An empty list in its place would
 * still be a list. */
static int remove_list(const char *path) {
  filesec_t security = filesec_init();
  int outcome = -1;
  int reason;

  if (security == NULL) {
    return -1;
  }
  if (filesec_set_property(security, FILESEC_ACL, _FILESEC_REMOVE_ACL) == 0) {
    outcome = chmodx_np(path, security);
  }
  reason = errno;
  filesec_free(security);
  errno = reason;
  return outcome;
}

int nn_access_list_copy(const char *from, const char *to) {
  acl_t list = acl_get_file(from, ACL_TYPE_EXTENDED);
  int outcome;
  int reason;

  if (list == NULL) {
    /* A file with no list, and one whose file system keeps none. */
    if (errno != ENOENT && errno != ENOTSUP) {
      return -1;
    }
    list = acl_get_file(to, ACL_TYPE_EXTENDED);
    if (list == NULL) {
      return errno == ENOENT || errno == ENOTSUP ? 0 : -1;
    }
    acl_free(list);
    return remove_list(to);
  }
  outcome = acl_set_file(to, ACL_TYPE_EXTENDED, list);
  reason = errno;
  acl_free(list);
  errno = reason;
  return outcome;
}

#else

int nn_access_list_copy(const char *from, const char *to) {
  (void)from;
  (void)to;
  return 0;
}

#endif
