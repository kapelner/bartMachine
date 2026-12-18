"""Sphinx configuration: sphinx-build -W -b html docs docs/_build/html (needs the package installed, with the extra "docs")."""
import bartmachine

project = "bartmachine"
author = "Adam Kapelner and Justin Bleich"
copyright = "2014-2026, Adam Kapelner and Justin Bleich"
release = version = bartmachine.__version__

extensions = ["myst_nb", "sphinx.ext.autodoc", "sphinx.ext.intersphinx"]
exclude_patterns = ["_build", "jupyter_execute"]
html_theme = "furo"
html_title = f"bartmachine {release}"

# The guide is run when it is written (jupyter nbconvert --execute --inplace docs/guide.ipynb), so that its outputs are in the repository and
# building the documentation fits no models.
nb_execution_mode = "off"
# $...$ and $$...$$ in the notebooks (the vignette's theory) as math
myst_enable_extensions = ["dollarmath", "amsmath"]

autodoc_member_order = "bysource"
autodoc_typehints = "description"
autodoc_type_aliases = {"Floats": "numpy.ndarray", "Ints": "numpy.ndarray"}
intersphinx_mapping = {
    "python": ("https://docs.python.org/3", None),
    "numpy": ("https://numpy.org/doc/stable", None),
    "sklearn": ("https://scikit-learn.org/stable", None),
    "matplotlib": ("https://matplotlib.org/stable", None),
}
