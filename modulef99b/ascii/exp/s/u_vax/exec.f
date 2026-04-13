      SUBROUTINE EXEC (COM)
C ======================================================================
C
C BUT : EXECUTER UNE COMMANDE DU SYSTEME HOTE
C ----- *** VERSION VAX ***
C
C PARAMETRES D'ENTREE : COM : CHAINE CONTENANT LA COMMANDE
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
      CHARACTER*(*) COM
C
      ISTAT = LIB$SPAWN (COM)
C
      END
