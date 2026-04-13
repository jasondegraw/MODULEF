      SUBROUTINE  CARET1(M,NOFR,NDIM,NIN,NAR,NBAR,NCODE,MOT,LSUP,LV)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DU NOMBRE DE NUMEROS DE REFERENCE  ET DES NUMEROS
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES :
C  ----------
C  NOFR : TABLEAU DES NUMEROS DE FRONTIERE
C  NIN  : INDIQUE QUELS SONT LES NUMEROS DE REFERENCE CHERCHES
C         1   POUR LES NUMEROS DES SOMMETS
C         2   POUR LES NUMEROS DES FRONTIERES ARETES
C         3   POUR LES FACES
C         4   CALCUL  DU NOMBRE DE MOTS SEULEMENT
C         5   NUMEROS DE TOUTES LES FRONTIERES:FACES,ARETES,SOMMETS
C EN SORTIE :
C --------
C  NAR  : TABLEAU DES NUMEROS DE REFERENCES
C  NBAR : DIMENSION DE NAR , PARAMETRE DE RETOUR
C  MOT  : NOMBRE DE MOTS DU TABLEAU
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION M(*),NOFR(*),NAR(LSUP,*)
C     INING : 1 FACES,ARETES,SOMMETS
C             2 ARETES SOMMETS
C             3 SOMMETS
      INING = NOFR(1)
      NN    = 1
      NN1   = 0
      NBAR  = 0
      IF (NIN .EQ. 1) THEN
C
C         === >   NIN = 1   ...NO DES SOMMETS ...
C
          NBAR = NBSOME(NCODE)
          IF (INING .EQ. 1) THEN
             NN = NN+NBFACE(NCODE)+NBARET(NCODE)
          ELSE IF (INING .EQ. 2) THEN
             NN = NN+NBARET(NCODE)
          END IF
      ELSE IF (NIN .EQ. 2) THEN
C
C         ===>     NIN = 2  ... NO DES ARETES ...
C
          IF (INING .NE. 3) THEN
              NBAR = NBARET(NCODE)
          ELSE IF (INING .EQ. 1) THEN
              NN   = NN+NBFACE(NCODE)
          END IF
      ELSE IF (NIN .EQ. 3) THEN
C
C         ===>      NIN = 3   ... NO DES FACES ...
C
          IF (INING .EQ. 1) NBAR = NBFACE(NCODE)
      ELSE IF (NIN .EQ. 5) THEN
C
C         ===>      NIN = 5  ...NO DE TOUTES LES FRONTIERES ...
C
          IF (INING .EQ. 1) THEN
             NBAR = NBFACE(NCODE) + NBARET(NCODE) + NBSOME(NCODE)
          ELSE IF (INING .EQ. 2) THEN
             NBAR = NBARET(NCODE) + NBSOME(NCODE)
             NN1  = NBFACE(NCODE)
          ELSE IF (INING .EQ. 3) THEN
             NBAR = NBSOME(NCODE)
             NN1  = NBFACE(NCODE) + NBARET(NCODE)
          END IF
      END IF
      DO 1  I=1,NBAR
            NAR(LV,I+NN1)=NOFR(NN+I)
    1 CONTINUE
C
                     MOT = 1   + NBSOME(NCODE)
      IF(INING.LE.2) MOT = MOT + NBARET(NCODE)
      IF(INING.LE.1) MOT = MOT + NBFACE(NCODE)
C
      END
