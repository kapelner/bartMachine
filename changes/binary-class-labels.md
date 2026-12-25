# The model file of a binary classification model holds its class labels

## NEWS: New functions
* The file that `bart_machine_save()` writes of a classification model with two classes holds the labels of the classes, as text, the one whose probability is predicted first, as the files of
  multiclass and ordinal models and of models with additions to the sampler do. `bart_machine_load()` needs no `y_levels` any more (its default is now `NULL`), and a model loaded in any of the
  languages predicts the same classes; without this a user who gave the labels in the wrong order had the classes swapped without a sign of it. `y_levels` is for files without labels: those of
  bartMachine 2.2, and of models that were fitted to 0/1 codes through the C or C++ interface. Labels given for a file that has its own must be the same in the same order; any others are an error.
  (In the bullet on `bart_machine_save()` of this section, "not the training data or the class labels (give them to `bart_machine_load(y_levels =)`)" becomes "and the labels of the classes, not the
  training data".)

## NEWS: Other
* C interface: `bart_set_labels()`, `bart_num_labels()` and `bart_label()` give a model the labels of its two classes and return them. `bart_save()` and `bart_serialize()` write the version of the model
  file that holds all of the model: 3 for a classification with labels, else 2 as before; `bart_save_version()` and `bart_serialize_version()` take 0 (that default), 1 and 2 (without labels) and 3.
  C++: `BartModel::labels()`, `set_labels()`, `serialize(version = 0)`.
* The MCP servers' `load_model` takes the class labels of a classification from its file, also in another session; its argument `class_labels` is for files without labels, and labels that
  contradict the file are an error.

## FINISHED: 2.3.0, Wrappers on the existing fits
- [x] **Class labels in the model file of a binary classification model.** Kind 2 in version 3 of the model file, texts `y_levels` (`bartMachine/inst/model_file_format.md`, "Classes", with the reasons and
      what older readers do); a classification without labels stays version 2 and a regression too, without a changed byte. All 13 packages give the engine the labels of the response after every
      fit and take those of a file when loading; labels that contradict the file, also in the other order, are the engine's error everywhere.
      Evidence:
      - Engine: labels of any text and length read back to the same bytes; one, three or two equal labels, invalid UTF-8, null characters, a text longer than the file and a file cut short anywhere are
        refused (`cpp_tests/test_model_file.cpp`, `test_c_interface.c`; 10 seeds in the fuzzing corpus).
      - `bindings/reference/classification/model.bart` is now with the labels "1" and "0" (26,236 bytes, 87 more); the former file stays as `model_v2.bart`, as `make_reference.py` still writes it
        without labels, and every package loads it, takes labels for it and writes it again. R's fit gives both files byte for byte, and so does every language's. The regression file did not change.
      - `bit-identity` identical to 3cd102c. The tests of every package cover the round trip, labels that contradict the file, files of versions 1 and 2, and damaged labels.

## ROADMAP
- Remove "Class labels in the model file of a binary classification model (multiclass files hold them since 2.3.0); until then every package lets the user set them after loading."
