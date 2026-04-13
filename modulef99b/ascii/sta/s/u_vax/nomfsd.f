      CHARACTER*80 FUNCTION NOMFSD (NOMGER, NOMSD)
C ======================================================================
C
C BUT : CREER UN NOM GENERIQUE
C ----- *** VERSION VAX ***
C
C PARAMETRES D'ENTREE :  NOMSD  : NOM DE LA S.D
C ---------------------
C
C PARAMETRES DE SORTIE : NOMGER : NOM GENERIQUE
C ----------------------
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
      CHARACTER*(*) NOMSD, NOMGER, NOM*256
      INTEGER I
C
      IF (NOMGER.EQ.' ') THEN
        NOM = 'SD_MODULEF.'//NOMSD
      ELSE
        NOM = NOMGER//'.'//NOMSD
      ENDIF
C
      I = 0
      NOMFSD=' '
      DO 10 J = 1, 256
         IF (NOM (J:J).NE.' ') THEN
            I = I + 1
            NOMFSD (I:I) = NOM (J:J)
            IF (I .GE. 80) RETURN
         ENDIF
   10 CONTINUE
C
      END
