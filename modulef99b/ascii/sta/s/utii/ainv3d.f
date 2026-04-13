      SUBROUTINE AINV3D(A,AINV,DET)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                 SP AINV3D ( DOUBLE PRECISION )
C                 ---------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : CALCUL DE LA MATRICE  AINV , COMPLEMENTAIRE DE LA MATRICE A
C     ---   I.E : A * AINV = AINV * A = DET(A) * I
C           ET CALCUL DU DETERMINANT DE A
C     REMARQUE :  DONC :  A -1 = AINV / DET(A)
C     PARAMETRES D APPEL :
C     ------------------
C     A      : MATRICE REELLE (3,3)
C     PARARMETRES RESULTATS :
C     ---------------------
C     AINV      : MATRICE REELLE (3,3)
C     DET       : LE DETERMINANT DE A
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR  : F PISTRE  INRIA
C ....................................................................
      DOUBLE PRECISION A(3,*),AINV(3,*),ASAUV(3,3),DET
C
      NTY = IINFO('REEL2')
      CALL TYPMOT(NTY,NBREMO)
      CALL TRTATA(A,ASAUV,9*NBREMO)
C
      AINV(1,1) = ASAUV(2,2) * ASAUV(3,3) - ASAUV(2,3) * ASAUV(3,2)
      AINV(2,2) = ASAUV(1,1) * ASAUV(3,3) - ASAUV(3,1) * ASAUV(1,3)
      AINV(3,3) = ASAUV(1,1) * ASAUV(2,2) - ASAUV(2,1) * ASAUV(1,2)
      AINV(1,2) = ASAUV(1,3) * ASAUV(3,2) - ASAUV(1,2) * ASAUV(3,3)
      AINV(2,1) = ASAUV(2,3) * ASAUV(3,1) - ASAUV(2,1) * ASAUV(3,3)
      AINV(1,3) = ASAUV(1,2) * ASAUV(2,3) - ASAUV(1,3) * ASAUV(2,2)
      AINV(3,1) = ASAUV(2,1) * ASAUV(3,2) - ASAUV(2,2) * ASAUV(3,1)
      AINV(2,3) = ASAUV(2,1) * ASAUV(1,3) - ASAUV(2,3) * ASAUV(1,1)
      AINV(3,2) = ASAUV(3,1) * ASAUV(1,2) - ASAUV(3,2) * ASAUV(1,1)
C
      DET = ASAUV(1,1) * AINV(1,1) + ASAUV(2,1) * AINV(1,2)
     +                             + ASAUV(3,1) * AINV(1,3)
C
      END
