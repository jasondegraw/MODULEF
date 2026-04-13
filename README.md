# The MODULEF Library #

The MODULEF library, based on the finite element method, enables numerous researchers, from university as well as from industry, to solve application problems such as: mesh generating, solution of time-dependent heat transfer problems, dynamic problems, eigenvalue problems, incompressible and compressible viscous fluid flow, non-linear problems, plate problems, etc. The library contains about 3000 procedures written in Fortran 77. These procedures were designed with the utmost concern for software portability.

The approach used in building this library of procedures is a combination of abstract approach and modular programming. By implementing a top-down design, mathematical formulations are split into successive operators. Many of these operators are already present in the MODULEF library and new mathematical operators are incorporated into the library as computational modules. In this manner the solutions of new problems can easily be incorporated.

## Capabilities ##

* Automatic generation and modification of two- and three-dimensional meshes.
* Specification of material characteristics or external forces by sub-domain or boundary section.
* Choice of type of finite element method, for example, conforming, non-conforming, hybrid, or mixed. For non-conforming methods the flow and stresses can be computed along with the temperature or displacement, or separately.
* The finite element library contains 
  * about 36 elements for thermal analysis:
     * two- and three-dimensional, and axisymmetric elements,
  * and about 61 elements for elasticity for isotropic and anisotropic materials:
     * two-dimensional plane stress or plane strain elements,
     * three-dimensional elements,
     * axisymmetric elements,
     * plate and shell elements, and
     * elements for hyper-elastic compressible and incompressible materials in non-linear elasticity.
  * and 4 elements for magnetism and 2 elements for piezoelectric materials.
* Linear systems can be solved using direct or iterative methods:
  * Direct methods: Cholesky, Crout or Gauss factorisation is used depending on the nature of the system matrix. The matrix storing technique is a skyline storage in main or secondary memory.
  * Iterative methods: Symmetric or non-symmetric linear systems are solved iteratively using a choice of conjugate gradient methods with or without preconditioning, or relaxation. Compact storage is used to store the matrices (only non-zero entries are stored).
* Solution methods for eigenproblems include inverse iteration, subspace iteration, Lanczos and QR methods.
* The solution of time-dependent thermal problems and dynamic problems by:
  * classical multi-step,
  * Gear multistep predictor-corrector,
  * 3rd - order semi implicit Runga-Kutta.
  * The step-size is selected automatically in the last two methods, as well as the order of the scheme for the Gear method.
* Non-linear elasticity:
  * the solution of unilateral contact problems with or without friction by iterative algorithms,
  * the calculation of stresses in two- or three-dimensional elastoplasticity and the visualisation of plastic zones,
  * the calculation of large deformations of compressible or incompressible hyperelastic solids (two- or three-dimensional, or axisymmetric).
* Solution of variational inequalities subject to bounded constraints by relaxation and complementarity.
* Solution of the Dirichlet problem for a biharmonic operator by a mixed finite element method of order 1 or 2.
* Calculation of velocities and pressure of a viscous incompressible fluid (Navier-Stokes equations).
* The computation of homogenised coefficients of composite structures.
* Decomposition of domains.
* Calculation of stresses and interpretation of results, for example:
  * calculation of error norms,
  * calculation of the sum of the element residues,
  * gluing together of two adjacent meshes and their corresponding solutions, etc.
* Several modules are available for the display of results, interactively or in batch, for example to plot two- or three-dimensional meshes, deformations, stresses, isovalues, velocities and streamlines in fluid mechanics, etc.

## Decompression Errors ##

Decompressing the `tgz` files lead to a few errors that may or may not be important:

```
$ tar xvzf ../modulef.tar.gz > /dev/null
tar: ./ascii/com.util/elm: Cannot create symlink to ‘elm1’: No such file or directory
tar: ./ascii/sta/s/lisp/keyboard.ins: Cannot create symlink to ‘../include/keyboard.ins’: No such file or directory
tar: ./ascii/sta/s/lang/keyboard.ins: Cannot create symlink to ‘../include/keyboard.ins’: No such file or directory
tar: Exiting with failure status due to previous errors

$ tar xvzf ../htmdoc.tar.gz > /dev/null
tar: ./FR/Guide1: Cannot create symlink to ‘Guide1-14’: No such file or directory
tar: ./FR/Guide2: Cannot create symlink to ‘Guide2-14’: No such file or directory
tar: ./FR/Guide3: Cannot create symlink to ‘Guide3-14’: No such file or directory
tar: ./FR/Guide4: Cannot create symlink to ‘Guide4-14’: No such file or directory
tar: ./FR/Guide5: Cannot create symlink to ‘Guide5-14’: No such file or directory
tar: ./FR/Guide6: Cannot create symlink to ‘Guide6-14’: No such file or directory
tar: ./FR/Guide7: Cannot create symlink to ‘Guide7-14’: No such file or directory
tar: ./GB/Guide1: Cannot create symlink to ‘Guide1-14’: No such file or directory
tar: ./GB/Guide2: Cannot create symlink to ‘Guide2-14’: No such file or directory
tar: ./GB/Guide3: Cannot create symlink to ‘Guide3-14’: No such file or directory
tar: ./GB/Guide5: Cannot create symlink to ‘Guide5-14’: No such file or directory
tar: ./GB/Guide6: Cannot create symlink to ‘Guide6-14’: No such file or directory
tar: Exiting with failure status due to previous errors
```
