      INTEGER FUNCTION ICYCLE(ENS,CARD,IDEP,IEL)
C ======================================================================
C BUT : RETOURNER LE IEL IEME ELEMENT D'UN ENSEMBLE CYCLIQUE
C ======================================================================
C ENTREE :
C     ENS   : ENSEMBLE DE NOMBRES ENTIERS OU REEL
C     CARD  : CARDINAL DE CET ENSEMBLE
C     IDEP  : ELEMENT DE DEPART POUR CET ENSEMBLE
C     IEL   : L'ELEMENT DEMANDE
C SORTIE :
C     ICYCLE : L'ELEMENT DEMANDE
C
C EXEMPLE :
C     ENS  = { 1 , 2 , 3 , 4 }
C     CARD = 4
C     IDEP = 3
C     IEL = 3
C     --> ICYCLE =  1
C ======================================================================
C PROGRAMMEUR : A.GOLGOLAB    INRIA AOUT 1988
C ======================================================================
C
      INTEGER ENS(*),CARD
C
      IPOINT = IDEP + IEL - 1
      IF ( IPOINT .NE. 0 ) IPOINT = MOD( IPOINT , CARD )
      IF ( IPOINT .EQ. 0 ) IPOINT = CARD
      ICYCLE = ENS(IPOINT)
C
      END
