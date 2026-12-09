# Don't do this
# This is a joke

import sys
import ctypes

ctypes.pythonapi.PyDict_SetItem(ctypes.py_object(sys._getframe().f_locals), ctypes.py_object("name"), ctypes.py_object("value"))

print(name)
