      SUBROUTINE DIPROD(SI,SM,ANORM)
C ----------------------------------------------------------------------
C PROGRAMMEUR : CONCA
C               D. STEER  -  INRIA
C               C. BOURGOIN  -  STAGE SNCF 1984  -
C
C ----------------------------------------------------------------------
C
C     CALCUL DE : ((( SI , SI )))
C
C ----------------------------------------------------------------------
      DOUBLE PRECISION SI(*),SM(*),ANORM
      COMMON/NSC002/NSTP,NSTU,NSTU2,NTRI,NSIU,NSFU,NSIP,NSFP
C
C     INITIALISATION
      ANORM=0.
C
C
      DO 20 I=1,NSTU2
      ANORM=ANORM+SI(I)*SM(I)
   20 CONTINUE
C
C
      END
