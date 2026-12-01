/*
 *  modload.c
 *
 *  Low-level module DB and dynamic code loading
 *
 *  See Copyright Notice in ciaoengine.pl
 */

#include <ciao/eng.h>
#include <ciao/os_defs.h>
#include <ciao/io_basic.h>

#if defined(FOREIGN_FILES)

#if defined(_WIN32) || defined(_WIN64)
#include <windows.h>
#include <stdio.h>
/* dlopen() and its companions over the Windows loader (the mode is
   ignored); a fully qualified path also locates the DLL's own
   dependencies, next to it (LOAD_WITH_ALTERED_SEARCH_PATH) */
#define RTLD_LAZY 0
#define RTLD_LOCAL 0
static void *dlopen(const char *path, int mode) {
  WCHAR native_path[MAXPATHLEN];
  (void)mode;
  if (!MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, path, -1, native_path, MAXPATHLEN))
    return NULL;
  for (WCHAR *p = native_path; *p != 0; p++) {
    if (*p == L'/') *p = L'\\';
  }
  DWORD search = 0;
  if ((native_path[0] != 0 && native_path[1] == L':' && native_path[2] == L'\\') ||
      (native_path[0] == L'\\' && native_path[1] == L'\\')) {
    search = LOAD_WITH_ALTERED_SEARCH_PATH;
  }
  return LoadLibraryExW(native_path, NULL, search);
}
static void *dlsym(void *handle, const char *name) {
  return (void *)GetProcAddress((HMODULE)handle, name);
}
static int dlclose(void *handle) {
  return FreeLibrary((HMODULE)handle) ? 0 : -1;
}
static char *dlerror(void) {
  static char error[48];
  snprintf(error, sizeof(error), "Windows error %lu", GetLastError());
  return error;
}
#else
#include <dlfcn.h>
#endif

#include <string.h>

#include <ciao/modload.h>

static void unload_if_present(char *module_name);

static void add_to_loaded_objects(char *module_name,
                                  void *handle,
                                  void (*end_func)(char *));

/* Dynamic linking options.  This is really OS dependant. */
/* And any other object can reference objects in the one we are loading */

#if defined(Solaris)
# if defined(RTLD_PARENT)
#  define LIB_LOADING_TYPE RTLD_LAZY | RTLD_LOCAL | RTLD_PARENT
# else
#  define LIB_LOADING_TYPE RTLD_LAZY | RTLD_LOCAL
# endif
#else
# define LIB_LOADING_TYPE RTLD_LAZY | RTLD_LOCAL
#endif


/* We maintain a list of objects loaded, in order to free up space if they
  are reloaded. The object is identified by its module_name and accesses to
  by a handle */

typedef struct lobj_ lobj_t;
struct lobj_ {
  lobj_t *next;
  void *handle;
  char *module_name;
  void (*end_func)(char *);                                       /* JFMC */
};

lobj_t *all_loaded_objects = NULL;                        /* Shared */



/* Report an error of dynlink/2: fmt with up to three strings (the
   message is sized to them: on macOS dlerror() lists every path that was
   tried, often more than 1KB) */
static void dynlink_failc(const char *fmt, const char *a, const char *b, const char *c) {
  size_t len = strlen(fmt) + strlen(a) + strlen(b) + strlen(c) + 1;
  char *msg = checkalloc_ARRAY(char, len);
  snprintf(msg, len, fmt, a, b, c);
  failc(msg);
  checkdealloc_ARRAY(char, len, msg);
}

/* dynlink(+File, +Module): dynamically load the File .so library, and set
  the Prolog-accesible predicates to be loaded inside Module. We delete it
  from the list of loaded objects, if needed, and then we add it. */

CBOOL__PROTO(prolog_dynlink)
{
  char *lib_name;
  char *module_name;
  int strindx;
  char libfunction[STATICMAXATOM];
  void *lib_handle;
  void (*init_func)(char *);
  void (*end_func)(char *);

  /* Extract the module name */

  DEREF(X(1), X(1));

  if (!TaggedIsATM(X(1)))
    USAGE_FAULT("dynlink/2: second argument must be an atom");
  module_name = (char *)GetString(X(1));

   /* Extract the string and *check* it is really a string */

  DEREF(X(0), X(0));
  if (!TaggedIsATM(X(0))) {
    dynlink_failc("dynlink(_, %s): first argument must be an atom",
                  module_name, "", "");
    return FALSE;
  }
  lib_name = (char *)GetString(X(0));

#if defined(DEBUG_TRACE)
  if (debug_dynlink) fprintf(stderr, "Linking %s\n", lib_name);
#endif

  if ((strindx = GetAtomLen(X(0))) > MAXPATHLEN)
    USAGE_FAULT("dynlink/2: full filename too long");

 /* If already loaded, unload it before. */

  unload_if_present(module_name);

  lib_handle = dlopen(lib_name, LIB_LOADING_TYPE); /* Open the .so library */
  if (lib_handle == NULL) {
    dynlink_failc("dynlink(%s, %s): could not load library\n %s)",
                  lib_name, module_name, dlerror());
    return FALSE;
  }


  /* Get the address of init_func */ 

  strcpy(libfunction, module_name);                 /* Construct the name */
  strcat(libfunction, "_init");               /* of the init function */
  init_func = (void (*)(char *))dlsym(lib_handle, libfunction);
  if (init_func == NULL){
    dlclose(lib_handle);
    dynlink_failc("dynlink(%s, %s): could not find initialization function",
                  lib_name, module_name, "");
    return FALSE;
  }

  /* JFMC: Get the address of the end_func */

  strcpy(libfunction, module_name);             /* Construct the name */
  strcat(libfunction, "_end");                 /* of the end function */
  end_func = (void (*)(char *))dlsym(lib_handle, libfunction);     
  if (end_func == NULL) {
    dlclose(lib_handle);    
    USAGE_FAULT("dynlink/2: could not find end function");
  }

  /* It is already in our address space. Add it to our list. */

  add_to_loaded_objects(module_name, lib_handle, end_func);

  /* Call the init function with the name of the module */

  (*init_func)(module_name);

  return TRUE;
}


/* dynunlink(+File): dynamically unload the File .so library */ /* JFMC */

CBOOL__PROTO(prolog_dynunlink)
{
  char *module_name;

   /* Extract the string and *check* it is really a string */

  DEREF(X(0), X(0));
  if (!TaggedIsATM(X(0)))
    USAGE_FAULT("dynunlink/1: first argument must be an atom");
  module_name = (char *)GetString(X(0));

#if defined(DEBUG_TRACE)
  if (debug_dynlink) fprintf(stderr, "Unlinking %s\n", module_name);
#endif

 /* If loaded, unload it. */

  unload_if_present(module_name);

  return TRUE;
}

/* Find and remove from the process space the object associated to
   module_name */

void unload_if_present(char *module_name)
{
  lobj_t *previous_object;
  lobj_t *to_remove = NULL;
  bool_t found = FALSE;

#if defined(DEBUG_TRACE)
  if (debug_dynlink) fprintf(stderr, "Unloading %s\n",module_name);
#endif

  if (all_loaded_objects){
    if (!strcmp(all_loaded_objects->module_name,module_name)){/* First in list? */
      to_remove = all_loaded_objects;
      all_loaded_objects = all_loaded_objects->next;
    } else {                            /* Second or third, or fourth...  */
      to_remove = all_loaded_objects->next;
      previous_object = all_loaded_objects;
      while (!found && to_remove)
        if (!strcmp(to_remove->module_name, module_name)) {
          previous_object->next = to_remove->next;
          found = TRUE;
        } else {
          previous_object = to_remove;
          to_remove = to_remove->next;
        }
    }

    if (to_remove) {
#if defined(DEBUG_TRACE)
      if (debug_dynlink) fprintf(stderr, "Closing handle for %s\n",module_name);
#endif
      (*to_remove->end_func)(to_remove->module_name);     /* JFMC / MCL */
      dlclose(to_remove->handle);
      checkdealloc_ARRAY(char,
                         strlen(to_remove->module_name)+1,
                         to_remove->module_name);
      checkdealloc_TYPE(lobj_t, to_remove);
    }
  }
#if defined(DEBUG_TRACE)
  if (debug_dynlink) fprintf(stderr, "all_loaded_objects = 0x%p\n", all_loaded_objects);
#endif
}


/* Associate an object with its module_name */

void add_to_loaded_objects(char *module_name,
                           void *handle,
                           void (*end_func)(char *))
{
  lobj_t *new_object = checkalloc_TYPE(lobj_t);

#if defined(DEBUG_TRACE)
  if (debug_dynlink) fprintf(stderr, "Adding %s\n",module_name);
#endif
  new_object->module_name = checkalloc_ARRAY(char, strlen(module_name)+1);
  strcpy(new_object->module_name, module_name);
  new_object->handle = handle;
  new_object->end_func = end_func; /* JFMC: will be called just before
                                      dlclose */
  new_object->next = (lobj_t *)all_loaded_objects;
  all_loaded_objects = new_object;
#if defined(DEBUG_TRACE)
  if (debug_dynlink) fprintf(stderr, "all_loaded_objects = 0x%p\n", all_loaded_objects);
#endif
}
#else 
CBOOL__PROTO(prolog_dynlink) {
  DEREF(X(0), X(0));
  if (!TaggedIsATM(X(0))) {
    USAGE_FAULT("dynlink/2: first argument must be an atom");
  }
#if defined(__EMSCRIPTEN__) /* TODO: known limitation, do not complain until we fix it */
#else
  char *lib_name = (char *)GetString(X(0));
  StreamPrintf(Error_Stream_Ptr, "{ERROR: dynlink: emulator not created with foreign files interface, cannot load '%s'}\n", lib_name);
  StreamPrintf(Error_Stream_Ptr, "{Please recompile with foreign files option turned on}\n");
#endif
  return FALSE;
}

CBOOL__PROTO(prolog_dynunlink) {
#if defined(__EMSCRIPTEN__) /* TODO: known limitation, do not complain until we fix it */
#else
  StreamPrintf(Error_Stream_Ptr, "{ERROR: dynunlink: emulator not created with foreign files interface}\n");
  StreamPrintf(Error_Stream_Ptr, "{Please recompile with foreign files option turned on}\n");
#endif
  return FALSE;
}
#endif
