%module binding
%{
#include "Rts.h"
#include "VehiclePythonBinding_stub.h"

HsInt32 _unsafe_vehicle_main(HsInt32 argc, HsPtr argv);

void _unsafe_vehicle_init(int argc, char **argv)
{
  /* The Haskell runtime must not replace the handler for SIGINT, as its own
   * handler shuts down the Haskell scheduler, after which the command that is
   * running never returns. */
  RtsConfig config = defaultRtsConfig;
  config.rts_opts = "--install-signal-handlers=no";
  hs_init_ghc(&argc, &argv, config);
}

void _unsafe_vehicle_free()
{
  hs_exit();
}

void _unsafe_python_write_stdout(const char * str) {
  PySys_FormatStdout("%s", str);
}

void _unsafe_python_write_stderr(const char * str) {
  PySys_FormatStderr("%s", str);
}
%}

%typemap(in) (int argc, char **argv) {
  /* Check if is a list */
  if (PyList_Check($input)) {
    int i;
    $1 = PyList_Size($input);
    $2 = (char **) malloc(($1+1)*sizeof(char *));
    for (i = 0; i < $1; i++) {
      PyObject *o = PyList_GetItem($input, i);
      if (PyUnicode_Check(o)) {
        $2[i] = (char *) PyUnicode_AsUTF8AndSize(o, 0);
      } else {
        PyErr_SetString(PyExc_TypeError, "list must contain strings");
        SWIG_fail;
      }
    }
    $2[i] = 0;
  } else {
    PyErr_SetString(PyExc_TypeError, "not a list");
    SWIG_fail;
  }
}

%typemap(freearg) (int argc, char **argv) {
  free((char *) $2);
}

int _unsafe_vehicle_main(int argc, char **argv);
void _unsafe_vehicle_init(int argc, char **argv);
void _unsafe_vehicle_free();
