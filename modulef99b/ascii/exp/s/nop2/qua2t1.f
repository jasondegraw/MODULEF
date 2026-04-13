C/MEMBR ADD NAME=QUA2T1,SSI=0
      SUBROUTINE QUA2T1(M,IANOP2,IANOP4,COOR,NDIM,INOP5Q,INOP5T,NEF)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DIVISER UN QUADRILATERE EN 2 TRIANGLES SUIVANT LA PLUS PETITE
C  ---   DIAGONALE. 
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  ---------------------
C  M      : SUPER-TABLEAU
C  INOP5Q : ADRESSE DE L'ELEMENT DANS NOP5 ANCIEN
C  INOP5T : 1ERE ADRESSE LIBRE DANS LE NOUVEAU NOP5
C  NUM    : NUMERO DU NOUVEAU SOMMET
C  PARAMETRES DE SORTIE :
C  ----------------------
C  NEF    : NOMBRE D'ELEMENTS FRONTALIERS
C  INOP5Q : MIS A JOUR
C  INOP5T : MIS A JOUR
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS : F.PISTRE        I.N.R.I.A.     05/83
C                 JF. BOUGEL  - 1993
C  ....................................................................
      DIMENSION M(*),NONO(20),NOPOI(10),NREF(8),COOR(NDIM,4),NST1(3,2),
     +          NAQ1(2,2),NST2(3,2),NAQ2(2,2)
      COMMON/UNITES/LEC,IMP,UUU(30)
      DATA NST1/1,2,3, 3,4,1/
      DATA NAQ1/1,2, 3,4/
      DATA NST2/2,3,4, 4,1,2/
      DATA NAQ2/2,3, 4,1/
      NMAE  = M(INOP5Q + 1)
      CALL CLNOPO(M,M,IANOP2,IANOP4,INOP5Q,NCGE,NDSDE,NNO,NONO,
     +            NPO,NOPOI,COOR,NREF)
      NEF = 0
      DO 20 IT = 1,2
C
C    TRIANGLE IT
C    -----------
         M(INOP5T    ) = 3
         M(INOP5T + 1) = 0
         M(INOP5T + 2) = NDSDE
         M(INOP5T + 3) = 3

         D1 = (COOR(1,1)-COOR(1,3))**2 + (COOR(2,1)-COOR(2,3))**2
         D2 = (COOR(1,2)-COOR(1,4))**2 + (COOR(2,2)-COOR(2,4))**2

         IF (D1 .LE. D2) THEN

            DO 10 IS = 1,3
               M(INOP5T+3+IS) = NOPOI(NST1(IS,IT))
 10         CONTINUE
            IF (NMAE .EQ. 0) THEN
               INOP5T = INOP5T + 7
            ELSE
               IF (NREF(4+NAQ1(1,IT)) .NE. 0 .OR. 
     +              NREF(4+NAQ1(2,IT)) .NE. 0) THEN
C     -------- MISE A JOUR DE INING ET NMAE
                  M(INOP5T + 1 ) = 7
                  M(INOP5T + 7 ) = 2
                  M(INOP5T + 8 ) = NREF(4+NAQ1(1,IT))
                  M(INOP5T + 9 ) = NREF(4+NAQ1(2,IT))
                  M(INOP5T + 10) = 0
                  M(INOP5T + 11) = NREF(NST1(1,IT))
                  M(INOP5T + 12) = NREF(NST1(2,IT))
                  M(INOP5T + 13) = NREF(NST1(3,IT))
                  INOP5T         = INOP5T + 14
                  NEF            = NEF + 1
               ELSE
                  IF (NREF(NST1(1,IT)) .NE. 0 .OR. 
     +                 NREF(NST1(2,IT)) .NE. 0 .OR.
     +                 NREF(NST1(3,IT)) .NE. 0) THEN
C     ----------- MISE A JOUR DE INING ET NMAE
                     M(INOP5T + 1 ) = 4
                     M(INOP5T + 7 ) = 3
                     M(INOP5T + 8 ) = NREF(NST1(1,IT))
                     M(INOP5T + 9 ) = NREF(NST1(2,IT))
                     M(INOP5T + 10) = NREF(NST1(3,IT))
                     INOP5T         = INOP5T + 11
CC                     NEF            = NEF + 1
                  ELSE
                     INOP5T = INOP5T + 7
                  END IF
               END IF
            ENDIF
         ELSE   
            DO 15 IS = 1,3
               M(INOP5T+3+IS) = NOPOI(NST2(IS,IT))
 15         CONTINUE
            IF (NMAE .EQ. 0) THEN
               INOP5T = INOP5T + 7
            ELSE
               IF (NREF(4+NAQ2(1,IT)) .NE. 0 .OR. 
     +             NREF(4+NAQ2(2,IT)) .NE. 0) THEN
C     -------- MISE A JOUR DE INING ET NMAE
                  M(INOP5T + 1 ) = 7
                  M(INOP5T + 7 ) = 2
                  M(INOP5T + 8 ) = NREF(4+NAQ2(1,IT))
                  M(INOP5T + 9 ) = NREF(4+NAQ2(2,IT))
                  M(INOP5T + 10) = 0
                  M(INOP5T + 11) = NREF(NST2(1,IT))
                  M(INOP5T + 12) = NREF(NST2(2,IT))
                  M(INOP5T + 13) = NREF(NST2(3,IT))
                  INOP5T         = INOP5T + 14
                  NEF            = NEF + 1
               ELSE
                  IF (NREF(NST2(1,IT)) .NE. 0 .OR. 
     +                NREF(NST2(2,IT)) .NE. 0 .OR.
     +                NREF(NST2(3,IT)) .NE. 0) THEN
C     ----------- MISE A JOUR DE INING ET NMAE
                     M(INOP5T + 1 ) = 4
                     M(INOP5T + 7 ) = 3
                     M(INOP5T + 8 ) = NREF(NST2(1,IT))
                     M(INOP5T + 9 ) = NREF(NST2(2,IT))
                     M(INOP5T + 10) = NREF(NST2(3,IT))
                     INOP5T         = INOP5T + 11
CC                     NEF            = NEF + 1
                  ELSE
                     INOP5T = INOP5T + 7
                  END IF
               END IF
            ENDIF
         ENDIF
 20   CONTINUE
      END
