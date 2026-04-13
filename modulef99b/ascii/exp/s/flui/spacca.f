      SUBROUTINE SPACCA(W,U,G,NOE)
C  *********************************************************
C              SUBROUTINE SPACCA
C
C  BUT: CONSTRUCTION DE U ET G A PARTIR DE W:
C  ---  U=MAX(W-1,0), G=MIN(W,1) (MODULE DAMIAN)
C  *********************************************************
C  PROGRAMMEURS: L.D.MARINI - P.PIETRA
C                IAN-CNR, PAVIA  DECEMBRE 1983
C  *********************************************************
      DIMENSION W(*),U(*),G(*)
      DO 2 I=1,NOE
      AMIN=W(I)
      AMAX=0.
      IF(AMIN.LE.1.) GO TO 1
      AMAX=AMIN-1.
      AMIN=1.
    1 U(I)=AMAX
      G(I)=AMIN
    2 CONTINUE
      END
