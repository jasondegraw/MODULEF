      SUBROUTINE REMNOD (IVAL,NUMERO,IDL,VALEUR,NUMNOD,RVALND,DVALND,
     .                   INDIC)
C
C***********************************************************************
C     BUT : DEFINITION DE CONDITIONS AUX LIMITES ISOLEES, INDEPENDAM-
C           MENT DES REFERENCES : POUR LE I-IEME NOEUD BLOQUE :
C           NUMNOD : TABLEAU ENTIER TEL QUE :
C           NUMNOD(1,I) : NUMERO DU NOEUD,
C           NUMNOD(2,I) : NUMERO DE SON D.-L. BLOQUE,
C                         LES NOEUDS BLOQUES EN X ET Y FIGURENT DONC
C           R             DEUX FOIS DANS CE TABLEAU,
C            VALND( I ) : TABLEAU REEL S.P./D.P. CONTENANT LA VALEUR
C           D             DU DEPLACEMENT IMPOSE CORRESPONDANT.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1991                 :
C-----------------------------------------------------------------------
C
      INTEGER          NUMNOD(2,*)
      REAL             RVALND(*)
      DOUBLE PRECISION DVALND(*)
      COMMON /CTFINT/  IBID1,CTFIN1(9),NBNDBL
      COMMON /CTFMMG/  IBID2,CTFMM1(8),NTYPE,CTFMM2
C
      NUMNOD(1,IVAL) = NUMERO
      NUMNOD(2,IVAL) = IDL
      IF (NTYPE.EQ.5)  THEN
         DVALND(IVAL) = DBLE(VALEUR)
      ELSE
         RVALND(IVAL) = VALEUR
      END IF
      IF (ABS (VALEUR).GT.1.E-15)  INDIC = 1
C
      END
