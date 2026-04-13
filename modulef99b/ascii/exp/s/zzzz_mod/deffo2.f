      DOUBLE PRECISION FUNCTION DEFFO2(NR,X,Y)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT: DEFINIR L'UTILISATEUR UNE OU PLUSIEURS FONCTIONS.
C ---
C
C PARAMETRES D'ENTREE:
C -------------------
C  NR   = NUMERO DE REFERENCIE DE LA FONCTION
C  X, Y = POINT OU ON CALCULE LA FONCTION
C
C PARAMETRE DE SORTIE:
C -------------------
C  DEFFO2 = VALEUR DE LA FONCTION
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: F. PALMA, INRIA ET UNIV. MALAGA, FEVRIER-88.
C ....................................................................
      INTEGER NR
      REAL X,Y
C
C     IF (NR.EQ.1) THEN
C      DEFFO2 = F1(X,Y)
C     ELSEIF (NR.EQ.2) THEN
C      DEFFO2 = F2(X,Y)
C     ...
C     ENDIF
C
 1000 FORMAT(' %% ERREUR DEFFO2: FONCTION NON PROGRAMMEE')
      DEFFO2 = 0.D0
      WRITE(IINFO('I'),1000)
      CALL ARRET(9878)
      END
