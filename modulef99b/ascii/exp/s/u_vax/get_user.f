      CHARACTER*12  FUNCTION GET_USER (I)
C ======================================================================
C
C BUT : RETOURNER LE NOM DE L'UTILISATEUR
C ----- *** VERSION VAX ***
C
C PARAMETRES D'ENTREE : I  NE SERT A RIEN, MAIS IL EN FAUT BIEN UN !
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
      INCLUDE  '($JPIDEF)'
      INCLUDE  '($SSDEF)'
C
      INTEGER*4 SYS$GETJPI
      INTEGER*2 ITEM (8)
C
      DATA ITEM /12, JPI$_USERNAME ,0,0,0,0,0,0/
C
      EQUIVALENCE (IADDTCP, ITEM (3))
C
      IADDTCP = %LOC (GET_USER)
      ISTAT   = SYS$GETJPI (,,,ITEM,,,)
C
      IF (ISTAT .NE. SS$_NORMAL) THEN
         GET_USER (1:12) = 'SMR         '
      END IF
C
      END
