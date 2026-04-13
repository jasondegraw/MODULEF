C/MEMBR ADD NAME=SUNOC1,SSI=0
      SUBROUTINE SUNOC1(M,COOR,NDIM,INOP5Q,INOP5T,NEF,IANOP2,IANOP4)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DIVISER UN QUADRILATERE NON CONVEXE EN 2 TRIANGLES.
C  ---   
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  ---------------------
C  M      : SUPER-TABLEAU
C  INOP5Q : ADRESSE DE L'ELEMENT DANS NOP5 ANCIEN
C  INOP5T : 1ERE ADRESSE LIBRE DANS LE NOUVEAU NOP5
C  NUM    : NUMERO DU NOUVEAU SOMMET
C  IANOP2 : ADRESSE DU TABLEAU NOP2
C  IANOP4 : ADRESSE DU TABLEAU NOP4
C  PARAMETRES DE SORTIE :
C  ----------------------
C  NEF    : NOMBRE D'ELEMENTS FRONTALIERS
C  INOP5Q : MIS A JOUR
C  INOP5T : MIS A JOUR
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : JF. BOUGEL  - 1993
C  ....................................................................
      DIMENSION M(*),NONO(20),NOPOI(10),NREF(8),COOR(NDIM,4),NST1(3,2),
     +          NAQ1(2,2),NST2(3,2),NAQ2(2,2)
      INTEGER GEOM(4),G1(3),G2(3)
      COMMON/UNITES/LEC,IMP,UUU(30)
      DATA NST1/1,2,3, 3,4,1/
      DATA NAQ1/1,2, 3,4/
      DATA NST2/2,3,4, 4,1,2/
      DATA NAQ2/2,3, 4,1/
 1000 FORMAT(' %% ERREUR SUNOC1 : ELEMENT NON QUADRANGLE ')
      NMAE  = M(INOP5Q + 1)
      CALL CLNOPO(M,M,IANOP2,IANOP4,INOP5Q,NCGE,NDSDE,NNO,NONO,
     +            NPO,NOPOI,COOR,NREF)
      IF (NCGE .NE. 4) THEN
         WRITE(IMP,1000)
         STOP
      END IF
      NEF = 0

      DO 1 IS = 1,3
         G1(IS) = NST1(IS,1)
         G2(IS) = NST1(IS,2)
 1    CONTINUE
      
C      CALL MESEL2(COOR,G1,1,QUAL1,SURFAC,IRET1)
      CALL MESELE(COOR,G1,1,QUAL1,SURFAC,IRET1)
C      CALL MESEL2(COOR,G2,1,QUAL2,SURFAC,IRET2)               
      CALL MESELE(COOR,G2,1,QUAL2,SURFAC,IRET2)               
      IF (IRET1 .EQ. 0 .AND.
     +    IRET2 .EQ. 0) THEN
         GOTO 30
      ELSE
         GOTO 40
      ENDIF
         
 30   CONTINUE

      DO 20 IT = 1,2
C
C     TRIANGLE IT
C     -----------
         M(INOP5T    ) = 3
         M(INOP5T + 1) = 0
         M(INOP5T + 2) = NDSDE
         M(INOP5T + 3) = 3
         
         DO 10 IS = 1,3
            M(INOP5T+3+IS) = NOPOI(NST1(IS,IT))
 10      CONTINUE
         IF (NMAE .EQ. 0) THEN
            INOP5T = INOP5T + 7
         ELSE
            IF (NREF(4+NAQ1(1,IT)) .NE. 0 .OR. 
     +          NREF(4+NAQ1(2,IT)) .NE. 0) THEN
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
     +             NREF(NST1(2,IT)) .NE. 0 .OR.
     +             NREF(NST1(3,IT)) .NE. 0) THEN
C     ----------- MISE A JOUR DE INING ET NMAE
                  M(INOP5T + 1 ) = 4
                  M(INOP5T + 7 ) = 3
                  M(INOP5T + 8 ) = NREF(NST1(1,IT))
                  M(INOP5T + 9 ) = NREF(NST1(2,IT))
                  M(INOP5T + 10) = NREF(NST1(3,IT))
                  INOP5T         = INOP5T + 11
CC                  NEF            = NEF + 1
               ELSE
                  INOP5T = INOP5T + 7
               END IF
            END IF
         ENDIF
 20   CONTINUE

      RETURN

 40   CONTINUE

      DO 25 IT = 1,2
C
C     TRIANGLE IT
C     -----------
         M(INOP5T    ) = 3
         M(INOP5T + 1) = 0
         M(INOP5T + 2) = NDSDE
         M(INOP5T + 3) = 3
         
         DO 15 IS = 1,3
            M(INOP5T+3+IS) = NOPOI(NST2(IS,IT))
 15      CONTINUE
         IF (NMAE .EQ. 0) THEN
            INOP5T = INOP5T + 7
         ELSE
            IF (NREF(4+NAQ2(1,IT)) .NE. 0 .OR. 
     +          NREF(4+NAQ2(2,IT)) .NE. 0) THEN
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
     +              NREF(NST2(2,IT)) .NE. 0 .OR.
     +              NREF(NST2(3,IT)) .NE. 0) THEN
C     ----------- MISE A JOUR DE INING ET NMAE
                  M(INOP5T + 1 ) = 4
                  M(INOP5T + 7 ) = 3
                  M(INOP5T + 8 ) = NREF(NST2(1,IT))
                  M(INOP5T + 9 ) = NREF(NST2(2,IT))
                  M(INOP5T + 10) = NREF(NST2(3,IT))
                  INOP5T         = INOP5T + 11
CC                  NEF            = NEF + 1
               ELSE
                  INOP5T = INOP5T + 7
               END IF
            END IF
         ENDIF
 25   CONTINUE

      END
