"""Tests for ``capgen_compat._state_machine.CCPP_STATE_MACH``."""

import os
import sys
import unittest

_CAM_ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), os.pardir,
                                         os.pardir, os.pardir, os.pardir))
_COMPAT_DIR = os.path.join(_CAM_ROOT, "cime_config", "capgen_compat")
_CCPP_DIR = os.path.join(_CAM_ROOT, "ccpp_framework", "capgen")

# Add capgen compat layer FIRST so the flat-module shims win over
# any same-name modules that might live elsewhere on the path.
if _COMPAT_DIR not in sys.path:
    sys.path.insert(0, _COMPAT_DIR)
# Add capgen itself so the compat shims' internal imports resolve.
if _CCPP_DIR not in sys.path:
    sys.path.append(_CCPP_DIR)

# pylint: disable=wrong-import-position

from _state_machine import CCPP_STATE_MACH


class TestCCPPStateMachine(unittest.TestCase):

    def test_transitions_returns_list(self):
        phases = CCPP_STATE_MACH.transitions()
        self.assertIsInstance(phases, list)
        self.assertGreater(len(phases), 0)

    def test_transitions_include_canonical_phases(self):
        phases = CCPP_STATE_MACH.transitions()
        for expected in ('register', 'init', 'run', 'final'):
            self.assertIn(expected, phases)

    def test_transitions_returns_new_list_each_call(self):
        first  = CCPP_STATE_MACH.transitions()
        first.append('mutated')
        third = CCPP_STATE_MACH.transitions()
        self.assertNotIn('mutated', third)


if __name__ == '__main__':
    unittest.main()
