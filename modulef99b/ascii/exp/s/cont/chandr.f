      SUBROUTINE CHANDR (M,A)
C
C***********************************************************************
C     BUT : REMPLACER EN MEMOIRE CENTRALE LE VECTEUR MUA5 OU AMAT6 DE
C           LA MATRICE DE RIGIDITE SANS CONDITIONS AUX LIMITES PAR
C           CELUI DE LA MATRICE DE RIGIDITE AVEC CONDITIONS AUX LIMITES
C           APRES LES CALCULS DE RESIDUS.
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
      CALL RETORN (M,35,NFMATR,NIMATR,SDEX)
      REWIND (UNIT=NFMATR)
      READ (NFMATR)  LA,(A(I),I=1,LA)
C
      END
