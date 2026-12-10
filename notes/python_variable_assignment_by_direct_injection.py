# Don't do this
# This is a joke

import sys
import ctypes

ctypes.pythonapi.PyDict_SetItem(ctypes.py_object(sys._getframe().f_locals), ctypes.py_object("x"), ctypes.py_object("x_value"))

print(x)



object.__getattribute__(sys.modules[__name__], "__dict__").__setitem__("y", "y_value")

print(y)
