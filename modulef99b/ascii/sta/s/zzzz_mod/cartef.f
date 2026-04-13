      SUBROUTINE CARTEF(XI,PHI)
C ********************************************
C   BUT : DONNER LA CARTE DE DEFINITION D'UNE COQUE DE REVOLUTION
C   -----
C       EN ENTREE :
C              XI : ABSCISSE DU POINT
C       EN SORTIE
C             PHI (2,5) :
C             PHI(1:2,1) CONTIENT (R,H) LE COUPLE RAYON , HAUTEUR
C             PHI(1:2,2) CONTIENT LA DERIVEE DE  (R,H)
C             PHI(1:2,3) CONTIENT LA DERIVEE SECONDE (R,H)
C             PHI(1:2,4) CONTIENT LA DERIVEE TROISIEME (R,H)
C             PHI(1:2,5) CONTIENT LE COUPLE (E,E') OU E EST L'EPAISSEUR
C *********************************************************************
      DOUBLE PRECISION XI, PHI(2,5)
  100 FORMAT(' ** ERREUR CARTEF: SUBROUTINE A PROGRAMMER PAR L'
     +  ,'''UTILISATEUR')
      IMPRIM = IINFO('I')
      WRITE(IMPRIM,100)
      CALL ARRET(100)
      END
