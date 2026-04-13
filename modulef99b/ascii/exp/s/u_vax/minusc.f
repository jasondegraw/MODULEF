       CHARACTER*1 FUNCTION MINUSC (C)
C ======================================================================
C
C BUT : TRANSFORMER UNE LETTRE MAJUSCULE EN MINUSCULE (NORME ASCII)
C ----- *** VERSION VAX ***
C
C PARAMETRES D'ENTREE :      C : LETTRE A TRANSFORMER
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
      CHARACTER*1 C
C
      I = ICHAR (C)
      IF (65 .LE. I .AND. I .LE. 90) THEN
         MINUSC = CHAR (I+32)
      ELSE
         MINUSC = C
      ENDIF
C
      END
