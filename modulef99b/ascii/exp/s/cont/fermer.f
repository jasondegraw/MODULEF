      SUBROUTINE FERMER (UNITE)
C
C***********************************************************************
C     BUT : REALISATION D'UNE INSTRUCTION CLOSE POUR UN FICHIER, AVEC
C           POSSIBILITE D'ECRITURE DE CETTE ACTION.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1990                 :
C-----------------------------------------------------------------------
C
      CHARACTER  NOMFIC*72
      INTEGER    UNITE
C
      IMPRE = IINFO ('BAVARD')
      IF (IMPRE.GT.10)  THEN
         INQUIRE (UNIT=UNITE,ERR=1,NAME=NOMFIC)
         WRITE (IINFO ('I'),'(//'' FERMETURE DU FICHIER :''/1X,A/10X,''U
     .NITE LOGIQUE : '',I5)')  NOMFIC,UNITE
      END IF
      CLOSE (UNITE)
      RETURN
C
    1 WRITE (IINFO ('I'),'(//''  %% ERREUR FERMER : ERREUR A LA FERMETUR
     .E DU FICHIER D''''UNITE LOGIQUE '',I5)')  UNITE
      CALL ARRET (102)
C
      END
