      SUBROUTINE RMNOFR (NUMERO,NUREF,NODL,NOFR)
C
C***********************************************************************
C     BUT : REMPLISSAGE DU TABLEAU NOFR POUR LA CONSTRUCTION DE LA
C           S.D. BDCL : POUR LA I-IEME REFERENCE DE BLOCAGE :
C           NOFR(1,I) : NUMERO DE REFERENCE,
C           NOFR(2,I) : NUMERO DU D.-L. BLOQUE.
C           UNE REFERENCE DE BLOCAGE EN X ET Y FIGURE DEUX FOIS, LA
C           PREMIERE DANS LA PREMIERE PARTIE (1 A NBRFX) DECRIVANT LES
C           BLOCAGES EN X ET LA SECONDE DANS LA DEUXIEME PARTIE
C           (NBRFX+1 A NBRFX+NBRFY) DECRIVANT LES BLOCAGES EN Y.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1991                 :
C-----------------------------------------------------------------------
C
      INTEGER         NOFR(2,NBFR)
      COMMON /CTFMMG/ IBID1,CTFMM1(9),NBFR
C
      NOFR(1,NUMERO) = NUREF
      NOFR(2,NUMERO) = NODL
C
      END
