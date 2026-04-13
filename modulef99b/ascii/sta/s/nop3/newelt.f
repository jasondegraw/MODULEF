      SUBROUTINE NEWELT(NO1,NO2,NO3,NR1,NR2,NR3)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : CONSTRUIRE LE TABLEAU DES POINTS ET DES REFERENCES DU NOUVEL
C   ---      ELEMENT
C    PARAMETRES :
C  NO1 : TABLEAU DES NOEUDS DU PREMIER ELEMENT
C  NO2 : TABLEAU DES NOEUDS DU DEUXIEME ELEMENT
C  NO3 : TABLEAU DES NOEUDS DU NOUVEL ELEMENT
C  NR1 : TABLEAU DES REFERENCES DU PREMIER ELEMENT
C  NR2 : TABLEAU DES REFERENCES DU DEUXIEME ELEMENT
C  NR3 : TABLEAU DES REFERENCES DU NOUVEL ELEMENT
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    PROGRAMMEUR : S. FAYOLLE              INRIA   1986
C  ....................................................................
      DIMENSION NO1(4),NO2(4),NO3(6),NR1(8),NR2(8),NR3(12)
      LOGICAL ICF1,ICF2,ICF3
  100 FORMAT(/,' %% ERREUR NEWELT : DONNEES ERRONEES :',/)
      IMPRIM = IINFO('IMPRIMANTE')
C  RECHERCHE DU TYPE DE JONCTION DES TRIANGLES
      N1 = NO1(1)
      N2 = NO1(2)
      N3 = NO1(3)
      ICF1 = .FALSE.
      ICF2 = .FALSE.
      ICF3 = .FALSE.
      DO 1 I=1,4
        IF(N1 .EQ. NO2(I)) ICF1 = .TRUE.
        IF(N2 .EQ. NO2(I)) ICF2 = .TRUE.
        IF(N3 .EQ. NO2(I)) ICF3 = .TRUE.
    1 CONTINUE
      IF (ICF1 .AND. ICF2) THEN
        ICF = 1
      ELSE
        IF (ICF2 .AND. ICF3) THEN
          ICF = 2
        ELSE
          IF (ICF1) THEN
            ICF = 3
          ELSE
            IF (ICF3) THEN
              ICF = 4
            ELSE
              WRITE(IMPRIM,100)
              STOP
            END IF
          END IF
        END IF
      END IF
C  RECHERCHE DES DEUX POINTS DU DEUXIEME TRIANGLE A RAJOUTER
      NRAJ = 0
      DO 2 I=1,4
        N1 = NO2(I)
        DO 3 J=1,4
          IF(N1 .EQ. NO1(J)) GO TO 2
    3   CONTINUE
        IF (NRAJ .EQ. 0) THEN
          NRAJ=I
          GO TO 2
        ELSE
         NRAK=I
         GO TO 4
        END IF
    2 CONTINUE
    4 CONTINUE
C  CONSTRUCTION DE L ELEMENT SELON LE CAS DE JONCTION
      IF (ICF .EQ. 1) THEN
        NO3(1) = NO1(4)
        NO3(2) = NO1(1)
        NO3(3) = NO2(NRAJ)
        NO3(4) = NO2(NRAK)
        NO3(5) = NO1(2)
        NO3(6) = NO1(3)
        NR3(1) = NR1(4)
        NR3(2) = NR1(1)
        NR3(3) = NR2(NRAJ)
        NR3(4) = NR2(NRAK)
        NR3(5) = NR1(2)
        NR3(6) = NR1(3)
        NR3(7) = NR1(8)
        NR3(8) = ITVR(NO3(2),NO3(3),NO2,NR2)
        NR3(9) = ITVR(NO3(3),NO3(4),NO2,NR2)
        NR3(10) = ITVR(NO3(4),NO3(5),NO2,NR2)
        NR3(11) = NR1(6)
        NR3(12) = NR1(7)
      ELSE
        IF (ICF .EQ. 2) THEN
          NO3(1) = NO1(1)
          NO3(2) = NO1(2)
          NO3(3) = NO2(NRAJ)
          NO3(4) = NO2(NRAK)
          NO3(5) = NO1(3)
          NO3(6) = NO1(4)
          NR3(1) = NR1(1)
          NR3(2) = NR1(2)
          NR3(3) = NR2(NRAJ)
          NR3(4) = NR2(NRAK)
          NR3(5) = NR1(3)
          NR3(6) = NR1(4)
          NR3(7) = NR1(5)
          NR3(8) = ITVR(NO3(2),NO3(3),NO2,NR2)
          NR3(9) = ITVR(NO3(3),NO3(4),NO2,NR2)
          NR3(10) = ITVR(NO3(4),NO3(5),NO2,NR2)
          NR3(11) = NR1(7)
          NR3(12) = NR1(8)
        ELSE
          IF (ICF .EQ. 3) THEN
            NO3(1) = NO1(3)
            NO3(2) = NO1(4)
            NO3(3) = NO2(NRAJ)
            NO3(4) = NO2(NRAK)
            NO3(5) = NO1(1)
            NO3(6) = NO1(2)
            NR3(1) = NR1(3)
            NR3(2) = NR1(4)
            NR3(3) = NR2(NRAJ)
            NR3(4) = NR2(NRAK)
            NR3(5) = NR1(1)
            NR3(6) = NR1(2)
            NR3(7) = NR1(7)
            NR3(8) = ITVR(NO3(2),NO3(3),NO2,NR2)
            NR3(9) = ITVR(NO3(3),NO3(4),NO2,NR2)
            NR3(10) = ITVR(NO3(4),NO3(5),NO2,NR2)
            NR3(11) = NR1(5)
            NR3(12) = NR1(6)
          ELSE
            IF (ICF .EQ. 4) THEN
              NO3(1) = NO1(2)
              NO3(2) = NO1(3)
              NO3(3) = NO2(NRAJ)
              NO3(4) = NO2(NRAK)
              NO3(5) = NO1(4)
              NO3(6) = NO1(1)
              NR3(1) = NR1(2)
              NR3(2) = NR1(3)
              NR3(3) = NR2(NRAJ)
              NR3(4) = NR2(NRAK)
              NR3(5) = NR1(4)
              NR3(6) = NR1(1)
              NR3(7) = NR1(6)
              NR3(8) = ITVR(NO3(2),NO3(3),NO2,NR2)
              NR3(9) = ITVR(NO3(3),NO3(4),NO2,NR2)
              NR3(10) = ITVR(NO3(4),NO3(5),NO2,NR2)
              NR3(11) = NR1(8)
              NR3(12) = NR1(5)
            END IF
          END IF
        END IF
      END IF
C
      END
