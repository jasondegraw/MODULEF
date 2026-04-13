      SUBROUTINE ELALIN (M)
C
C***********************************************************************
C     BUT : PROCEDURE DE RESOLUTION EN ELASTICITE.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, SEPTEMBRE 1991               :
C-----------------------------------------------------------------------
C
      INTEGER         M(*)
C
      IMPRE  = IINFO ('BAVARD')
      IMPRIM = IINFO ('I')
      IF (IMPRE.GT.0)  WRITE (IMPRIM,'(1H1//10X,19(1H-),23X,18(1H-)/31X,
     .''GYPTIS : ASSEMBLAGE''/10X,19(1H-),23X,18(1H-)//)')
C
C - - PROCES DE RESOLUTION EN ELASTICITE :
C - - ASSEMBLAGE DE LA MATRICE DE RIGIDITE
C
      CALL ASSMAT (M)
C
C - - ASSEMBLAGE DU SECOND MEMBRE
C
      CALL ASSECM (M)
C
C - - RESOLUTION
C
      IF (IMPRE.GT.0)  WRITE (IMPRIM,'(1H1//10X,19(1H-),23X,18(1H-)/31X,
     .''GYPTIS : RESOLUTION''/10X,19(1H-),23X,18(1H-)//)')
C
      CALL RESOLV (M)
C
C - - TRAITEMENT FINAL DES RESULTATS
C
      CALL FINALA (M)
C
      END
