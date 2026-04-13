      FUNCTION ITVR(N1,N2,NO,NR)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : TROUVER LA REFERENCE DE L ARETE DE SOMMET N1 ET N2 SUR UN
C   ---        RECTANGLE
C    PARAMETRES :
C    ----------
C  NO : TABLEAU DES POINTS
C  NR : TABLEAU DES REFERENCES DES POINTS ET DES ARETES
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    PROGRAMMEUR : S.FAYOLLE             INRIA    1986
C  ....................................................................
      DIMENSION NO(*),NR(*)
  100 FORMAT(/,' %% ERREUR ITVR : DONNEES ERRONEES :',/)
      IMPRIM = IINFO('IMPRIMANTE')
C  NUMERO LOCAL DES POINTS
      IP1 = 0
      IP2 = 0
      DO 1 I=1,4
        IF (N1 .EQ. NO(I)) IP1 =I
        IF (N2 .EQ. NO(I)) IP2 =I
    1 CONTINUE
C  NUMERO LOCAL DE L ARETE
      IP3 = MIN(IP1,IP2)
      IP4 = MAX(IP1,IP2)
        IF (IP3 .EQ. 1 .AND. IP4 .EQ. 2) THEN
          IAR = 1
        ELSE
          IF (IP3 .EQ. 2 .AND. IP4 .EQ. 3) THEN
            IAR = 2
          ELSE
            IF (IP3 .EQ. 3 .AND. IP4 .EQ. 4) THEN
              IAR = 3
            ELSE
              IF (IP3 .EQ. 1 .AND. IP4 .EQ. 4) THEN
                IAR = 4
              ELSE
                WRITE(IMPRIM,100)
                STOP
            END IF
          END IF
        END IF
      END IF
C  REFERENCE
      ITVR = NR(IAR+4)
C
      END
