"""
The URLs and tags provided in this script are read by buildlib to build
and install the MUSICA library, as well as to download the MUSICA configuration.
"""

# Any of these schemes in a suite needs the MUSICA library: the TUV-x
# photolysis scheme can serve a suite that has no MICM chemistry.
MUSICA_CCPP_SCHEME_NAMES = frozenset(("musica_ccpp", "musica_ccpp_photolysis",
                                      "musica_ccpp_tuvx_micm_map",
                                      "musica_ccpp_chemistry"))
MUSICA_CONFIG_DIR_NAME = "musica_configurations"
MUSICA_REPO_URL = "https://github.com/NCAR/musica.git"
MUSICA_TAG = "25fff7ae42d146bf3f83ad5ac18b3caac8701ddd"
CHEMISTRY_DATA_REPO_URL = "https://github.com/NCAR/cam-sima-chemistry-data.git"
CHEMISTRY_DATA_TAG = "1ea9d1b8b04980738894d30a864f9a000daf2e5c"

def suite_uses_musica(scheme_names) -> bool:
    """
    Return True if any of the physics schemes in <scheme_names>
    needs the MUSICA library and configuration data.

    >>> suite_uses_musica(["kessler", "musica_ccpp"])
    True
    >>> suite_uses_musica(["chem_photolysis_table", "musica_ccpp_photolysis"])
    True
    >>> suite_uses_musica(["kessler", "chem_photolysis_table"])
    False
    >>> suite_uses_musica([])
    False
    """
    return not MUSICA_CCPP_SCHEME_NAMES.isdisjoint(scheme_names)
