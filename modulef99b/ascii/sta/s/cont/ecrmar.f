      SUBROUTINE ECRMAR (M,A)
C
C***********************************************************************
C     BUT : ECRIRE SUR LE FICHIER "NOMGEN"//'MA%R.DAT' LE TABLEAU DES
C           COEFFICIENTS DE LA MATRICE DE RIGIDITE AVEC CONDITIONS AUX
C           LIMITES (MAU5 OU AMAT6), POUR LES CALCULS DE RESIDUS.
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
      REWIND NFMATR
      WRITE (NFMATR)  LA,(A(I),I=1,LA)
C
      END
