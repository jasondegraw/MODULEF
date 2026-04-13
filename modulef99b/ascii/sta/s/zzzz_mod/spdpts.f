      SUBROUTINE SPDPTS(NPOINT,MPPOI,MNRPC,XMCOOP)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : SAISIR LES POINTS CARACTERISTIQUES ( CF APNOPO )
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION MPPOI(*),MNRPC(*),XMCOOP(*)
  100 FORMAT(' ** ERREUR SPDPTS: SUBROUTINE A PROGRAMMER PAR L'
     +  ,'''UTILISATEUR')
      IMPRIM = IINFO('I')
      WRITE(IMPRIM,100)
      CALL ARRET(100)
      END
