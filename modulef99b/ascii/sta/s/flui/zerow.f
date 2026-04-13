      SUBROUTINE ZEROW(U,G,NP,NP1,INDW)
C  **************************************************************
C              SUBROUTINE ZEROW
C
C  BUT: CONSTRUCTION DU DOMAIN OU LA SUPER-SOLUTION EST ZERO
C  ---  (MODULE DAMIAN)
C  **************************************************************
C  PROGRAMMEURS:  L.D.MARINI - P.PIETRA
C                 IAN-CNR, PAVIA  DECEMBRE 1983
C  **************************************************************
      DIMENSION U(*),G(*),INDW(*)
      NP1=0
      DO 1 I=1,NP
      SUM=U(I)+G(I)
      IF(SUM.EQ.0.) GO TO 1
      NP1=NP1+1
      INDW(NP1)=I
    1 CONTINUE
      END
