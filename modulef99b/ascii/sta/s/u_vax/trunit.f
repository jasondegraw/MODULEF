      SUBROUTINE TRUNIT (UNIT)
C ======================================================================
C
C BUT : TROUVER UN NUMERO D'UNITE LIBRE, C'EST-A-DIRE CONNECTE A AUCUN
C ----- FICHIER. CE SOUS-PROGRAMME PRECEDE SOUVENT LE S.P. OUVRIR
C       *** VERSION VAX ***
C
C PARAMETRES D'ENTREE : UNIT   : NUMERO D'UNITE DU FICHIER
C ---------------------
C
C AUTEUR :   SOCIETE SIMULOG
C --------   Les Quadrants
C            3, avenue du Centre
C            78182  Saint Quentin en Yvelines
C
C            tel : (1) 30.64.49.79
C
C ======================================= ( PRODUIT SIMULOG ) ==========
C
      INTEGER UNIT
      LOGICAL OP
C
      DO 1 I=10, 99
         INQUIRE (UNIT=I, OPENED=OP)
         IF (OP) GOTO 1
C
C ON VERIFIE QUE LE FICHIER N'EST PAS PRECONNECTE
C EVITER CALL OUVRIR(...), QUI PEUT IMPRIMER INUTILEMENT L'OUVERTURE
C
         OPEN  (I, STATUS='SCRATCH', ERR=1)
         CLOSE (I, STATUS='DELETE' , ERR=1)
         UNIT = I
         RETURN
1     CONTINUE
C
C EVITER CALL ARRET(XX), QUI CREERAIT UN CIRCUIT AVEC LA BIBLI. UTIL
C
      WRITE (IINFO('I'), *)' %%  ERREUR TRUNIT : IL N''Y A PLUS '
     &   ,'D''ETIQUETTE LIBRE',' ENTRE 10 ET 99'
      CALL TILT
C
      END
