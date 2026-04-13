      SUBROUTINE MAMIXT(A,ENU)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT    : CALCUL DE LA MATRICE A(U,V) POUR L'ELEMENT MIXT HHJ1
C
C PARAMETRES D'ENTREE
C ENU    : COEFFICIENT DE POISSON
C PARAMETRES RESULTATS
C A      : TABLEAU RESULTATS (A(3,3))
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: D.MARINI, LAN-CNR, PAVIA ET IRIA,JANVIER 1980
C ....................................................................
      DOUBLE PRECISION A,ENU,ENU1,ENU2,ENU3
      DIMENSION A(3,*)
      ENU1=1./(1.-ENU)
      ENU2=1./(ENU*ENU-1.)
      ENU3=ENU2*ENU
      A(1,1)=-ENU2
      A(1,2)=0.
      A(1,3)=ENU3
      A(2,1)=0.
      A(2,2)=ENU1*0.5
      A(2,3)=0.
      A(3,1)=ENU3
      A(3,2)=0.
      A(3,3)=-ENU2
      END
