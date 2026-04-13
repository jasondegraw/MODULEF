      SUBROUTINE CHANRD (M,A)
C
C***********************************************************************
C     BUT : REMPLACER EN MEMOIRE CENTRALE LE VECTEUR MUA5 OU AMAT6 DE
C           LA MATRICE DE RIGIDITE AVEC CONDITIONS AUX LIMITES PAR
C           CELUI DE LA MATRICE DE RIGIDITE SANS CONDITIONS AUX LIMITES
C           POUR LES CALCULS DE RESIDUS.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1991                 :
C-----------------------------------------------------------------------
C
      LOGICAL         PROF,SDEX
      INTEGER         M(*),A(*)
      COMMON /ALMUA / ALMUA1(18),LMUA5
      COMMON /ALAMAT/ ALAMA1(21),LAMAT6
      COMMON /CTFLOG/ PROF,CTFLO1(14)
C
      LA = LAMAT6
      IF (PROF)  LA = LMUA5
      CALL RETORN (M,34,NFMATD,NIMATD,SDEX)
      REWIND (UNIT=NFMATD)
      READ (NFMATD)  LA,(A(I),I=1,LA)
C
      END
