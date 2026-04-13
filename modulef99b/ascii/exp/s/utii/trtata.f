      SUBROUTINE TRTATA(M1,M2,L)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRANSFERT DU TABLEAU M1 DE LONGUEUR L DANS LE TABLEAU M2
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION M1(*),M2(*)
      IF (L.LE.0) RETURN
      DO 100 I = 1,L
  100 M2(I) = M1(I)
      END
