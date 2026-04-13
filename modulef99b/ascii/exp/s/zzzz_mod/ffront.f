      REAL FUNCTION FFRONT(ICOU,X,Y)
      IMPRIM = IINFO('I')
      WRITE(IMPRIM,100)
      CALL ARRET(100)
C 100 FORMAT(' ** ERROR FFRONT: SUBROUTINE TO BE PROGRAMMED BY'         #GB
C    +  ,'USER')                                                        #GB
C
  100 FORMAT(' ** ERREUR FFRONT: SUBROUTINE A PROGRAMMER PAR L'         #F
     +  ,'''UTILISATEUR')                                               #F
      FFRONT=0.
      END
