      SUBROUTINE ADDARB(NUFEN,ITEM)
C ======================================================================
C BUT : AJOUTER UN ITEM A L'ARBRE INTERACTIF
C ======================================================================
C ENTREE:
C     NUFEN : NUMERO DE LA FENETRE ASSOCIEE A L'ARBRE
C     ITEM  : ITEM A AJOUTER
C ======================================================================
C PROGRAMMEUR : ARDESHIR GOLGOLAB INRIA AVRIL 1988
C ======================================================================
C
C ======================================================================
C === INCLUDE DES VARIABLES ET DES COMMONS DE L'INTERACTIF
C ======================================================================
      PARAMETER(MAXFEN=4,MAXMEN=60,MAXITE=25,MAXGME=150)
      INTEGER NBFEIN
      REAL XMINFE(MAXFEN),XMAXFE(MAXFEN),YMINFE(MAXFEN),YMAXFE(MAXFEN)
      REAL HAUTXT(MAXFEN)
      INTEGER NBRMEN(MAXFEN)
      CHARACTER*20 NOMMEN(MAXFEN,MAXMEN)
      INTEGER NUMMEN(MAXFEN,MAXMEN)
      INTEGER ITEMEN(MAXGME)
      CHARACTER*20 EXPITE(MAXGME,MAXITE)
      CHARACTER*20 ITEHLP(MAXGME,MAXITE)
      INTEGER NIVARB(MAXFEN)
      CHARACTER*20 ARBRE(MAXFEN,MAXITE)
      INTEGER NIVTXT(MAXFEN),MENAFF(MAXFEN)
      COMMON/INTNUM/NBFEIN,XMINFE,XMAXFE,YMINFE,YMAXFE,NUMMEN,ITEMEN,
     +              NIVARB,NBRMEN,HAUTXT,NIVTXT,MENAFF
      COMMON/INTCAR/NOMMEN,EXPITE,ARBRE
      COMMON/INTHLP/ITEHLP
C
C ======================================================================
      CHARACTER*(*) ITEM
C
      IF ( NUFEN .GT. MAXFEN ) CALL TILT
C
      NIVARB(NUFEN) = NIVARB(NUFEN) + 1
      IF ( NIVARB(NUFEN) .GT. MAXITE ) CALL TILT
C
      ARBRE(NUFEN,NIVARB(NUFEN)) = ' '
      ARBRE(NUFEN,NIVARB(NUFEN)) = ITEM
      RETURN
      END
