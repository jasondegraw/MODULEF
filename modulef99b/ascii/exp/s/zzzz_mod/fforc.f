      SUBROUTINE FFORC(F1,F2,X,Y)
C ****************************************************************
C
C    SUBROUTINE D'INTRODUCTION DES FORCES DANS LE MODULE NSKINC
C ****************************************************************
      DOUBLE PRECISION F1,F2
  100 FORMAT(' ** ERREUR FFORC: SUBROUTINE A PROGRAMMER PAR L'
     +  ,'''UTILISATEUR')
      IMPRIM = IINFO('I')
      WRITE(IMPRIM,100)
      CALL ARRET(100)
      END
