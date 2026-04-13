      SUBROUTINE FCONL(Z1,Z2,X,Y,NRF)
C *********************************************************************
C   SUBROUTINE FCONL PRISE EN COMPTE DES CONDITIONS AUX LIMITES
C    MODULE NSKINC
C *********************************************************************
      DOUBLE PRECISION Z1,Z2
  100 FORMAT(' ** ERREUR FCONL: SUBROUTINE A PROGRAMMER PAR L'
     +  ,'''UTILISATEUR')
      IMPRIM = IINFO('I')
      WRITE(IMPRIM,100)
      CALL ARRET(100)
      END
