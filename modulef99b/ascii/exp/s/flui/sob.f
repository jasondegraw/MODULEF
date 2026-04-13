      SUBROUTINE SOB(W,U,G,N)
C  *********************************************************
C              SUBROUTINE SOB
C
C  BUT: CONSTRUCTION DE W A PARTIR DE U ET G: W=U+G
C  ---  (MODULE DAMIAN)
C  *********************************************************
C  PROGRAMMEURS: L.D.MARINI - P.PIETRA
C                IAN-CNR, PAVIA  DECEMBRE 1983
C  *********************************************************
      DIMENSION W(*),U(*),G(*)
      DO 1 I=1,N
    1 W(I)=U(I)+G(I)
      END
