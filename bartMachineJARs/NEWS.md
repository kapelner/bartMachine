# bartMachineJARs 1.2.4
* Remove the GNU Trove JAR (`trove-3.0.3.jar`) and the GNU Lesser General Public License 2.1 text that covered it.
  bartMachine has used fastutil instead of Trove since 1.3.5, and its last Trove-derived class was removed in
  bartMachine 1.4.4, so nothing loads it. All bundled JARs are now under the Apache License 2.0.
* Derive the Author field from Authors@R (fixes the `R CMD check` NOTE that the two differed).

# bartMachineJARs 1.2.3
* Declare the package's MIT license consistently.
* Reconcile the bundled Java-library inventory and licensing notices.
* Include local copies of the Apache License 2.0 and GNU Lesser General Public License 2.1.
