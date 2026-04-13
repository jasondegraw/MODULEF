      DOUBLE PRECISION FUNCTION DEFFO1(NR,X)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT: DEFINIR L'UTILISATEUR UNE OU PLUSIEURS FONCTIONS.
C ---
C
C PARAMETRES D'ENTREE:
C -------------------
C  NR = NUMERO DE REFERENCIE DE LA FONCTION
C  X  = POINT OU ON CALCULE LA FONCTION
C
C PARAMETRE DE SORTIE:
C -------------------
C  DEFFO1 = VALEUR DE LA FONCTION
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: F. PALMA, INRIA ET UNIV. MALAGA, FEVRIER-88.
C ....................................................................
      INTEGER NR
      REAL X
C
C     IF (NR.EQ.1) THEN
C      DEFFO1 = F1(X)
C     ELSEIF (NR.EQ.2) THEN
C      DEFFO1 = F2(X)
C     ...
C     ENDIF
C
 1000 FORMAT(' %% ERREUR DEFFO1: FONCTION NON PROGRAMMEE')
      DEFFO1 = 0.D0
      WRITE(IINFO('I'),1000)
      CALL ARRET(9878)
      END
