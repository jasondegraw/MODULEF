        SUBROUTINE SPUVTH(CHAINE,NUMERO,X,Y,Z,LVAL,LVECT,VAL)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :   DESCRIPTION DES DONNEES NECESSAIRES AU CALCUL DES MATRICES
C  ---     ELEMENTAIRES POUR  UN PROBLEME DE THERMIQUE
C       
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE
C  ------------------
C    CHAINE    : MNEMONIQUE INDIQUANT LES DONNEES A FOURNIE
C    NUMERO    : NUMERO DE SOUS-DOMAINE DE L'ELEMENT, OU REFERENCE DE
C                LA FRONTIERE EN COURS DE TRAITEMENT
C    X,Y,Z     : COORDONNEES DES LV ELEMENTS COURANTS 
C    LVAL      : NOMBRE DE VALEURS A CALCULER 
C    LVECT     :  (NOMBRE D'ELEMENTS DANS UNE 
C                COULEUR) LORSQUE LES DONNEES PEUVENT ETRE DECRITES PAR 
C                GROUPE D'ELEMENTS (RHO - E - NU) SINON VAUT 1 (F GAMMA)
C
C  PARAMETRES DE SORTIE
C  --------------------  
C    VAL       : TABLEAU (LVAL, LVECT) CONTENANT POUR LES LVECT POINTS
C                D'ENTREE LES  LVAL VALEURS DES DONNEES.
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER NUMERO, LVAL, NCOMP, LVECT
      REAL VAL(LVAL,LVECT)
      DIMENSION X(LVECT),Y(LVECT),Z(LVECT)
      CHARACTER*4 CHAINE 
  100 FORMAT(' ** ERREUR SPUVTH: SUBROUTINE A PROGRAMMER PAR L'         #F
     +  ,'''UTILISATEUR')                                               #F
C 100 FORMAT(' ** ERROR SPUVTH: SUBROUTINE TO BE PROGRAMMED BY'         #GB
C    +  ,'USER')                                                        #GB
C
      IMPRIM = IINFO('I')
C
      IF (CHAINE .EQ. 'COND') THEN
         WRITE(IMPRIM,100)
         CALL ARRET(100)
C
      ELSEIF (CHAINE .EQ. 'SOUR') THEN
        WRITE(IMPRIM,100)
        CALL ARRET(100)
C
      ELSEIF (CHAINE .EQ. 'FLUX') THEN
         WRITE(IMPRIM,100)
        CALL ARRET(100)
C
      ENDIF
C
      END
