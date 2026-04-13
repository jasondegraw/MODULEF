      SUBROUTINE QUA4T1(M,IA2,IA4,COOR,NDIM,INOP5Q,INOP5T,NUM,X,Y,Z,NEF)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DIVISER UN QUADRILATERE EN 4 TRIANGLES
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  ---------------------
C  M      : SUPER-TABLEAU
C  INOP5Q : ADRESSE DE L'ELEMENT DANS NOP5 ANCIEN
C  INOP5T : 1ERE ADRESSE LIBRE DANS LE NOUVEAU NOP5
C  NUM    : NUMERO DU NOUVEAU SOMMET
C  NEF    : NOMBRE D'ELEMENTS FRONTALIERS
C  PARAMETRES DE SORTIE :
C  ----------------------
C  INOP5Q : MIS A JOUR
C  INOP5T : MIS A JOUR
C  X,Y,Z  : COORDONNEES DU POINT CREE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F.PISTRE        I.N.R.I.A.     05/83
C  ....................................................................
      DIMENSION M(*),NONO(20),NOPOI(10),NREF(8),COOR(NDIM,4),NSTR(2,4)
      COMMON/UNITES/LEC,IMP,UUU(30)
      DATA NSTR/1,2, 2,3, 3,4, 4,1/
 1000 FORMAT(' %% ERREUR QUA4T1 : ELEMENT NON QUADRANGLE ')
      NMAE  = M(INOP5Q + 1)
      CALL CLNOPO(M,M,IA2,IA4,INOP5Q,NCGE,NDSDE,NNO,NONO,
     +            NPO,NOPOI,COOR,NREF)
      IF (NCGE .NE. 4) THEN
         WRITE(IMP,1000)
         STOP
      END IF
      X = COOR(1,1) + COOR(1,2) + COOR(1,3) + COOR(1,4)
      Y = COOR(2,1) + COOR(2,2) + COOR(2,3) + COOR(2,4)
      X = X / 4.
      Y = Y / 4.
      IF ( NDIM .EQ. 3 ) THEN
         Z = COOR(3,1) + COOR(3,2) + COOR(3,3) + COOR(3,4)
         Z = Z / 4.
      END IF
      NEF = 0
      DO 20 IT=1,4
C
C    TRIANGLE IT
C    -----------
         M(INOP5T    ) = 3
         M(INOP5T + 1) = 0
         M(INOP5T + 2) = NDSDE
         M(INOP5T + 3) = 3
         DO 10 IS=1,2
            M(INOP5T+3+IS) = NOPOI(NSTR(IS,IT))
   10    CONTINUE
         M(INOP5T + 6) = NUM
         IF (NMAE .EQ. 0) THEN
            INOP5T = INOP5T + 7
                          ELSE
            IF (NREF(4+IT) .NE. 0) THEN
C           -- MISE A JOUR DE INING ET NMAE
               M(INOP5T + 1 ) = 7
               M(INOP5T + 7 ) = 2
               M(INOP5T + 8 ) = NREF(4+IT)
               M(INOP5T + 9 ) = 0
               M(INOP5T + 10) = 0
               M(INOP5T + 11) = NREF(IT)
               M(INOP5T + 12) = NREF(NSTR(2,IT))
               M(INOP5T + 13) = 0
               INOP5T         = INOP5T + 14
               NEF            = NEF + 1
                                   ELSE
               IF (NREF(IT) .NE. 0 .OR. NREF(NSTR(2,IT)) .NE. 0) THEN
C              -- MISE A JOUR DE INING ET NMAE
                  M(INOP5T + 1 ) = 4
                  M(INOP5T + 7 ) = 3
                  M(INOP5T + 8 ) = NREF(IT)
                  M(INOP5T + 9 ) = NREF(NSTR(2,IT))
                  M(INOP5T + 10) = 0
                  INOP5T         = INOP5T + 11
                  NEF            = NEF + 1
                                                                ELSE
                  INOP5T = INOP5T + 7
               END IF
            END IF
         END IF
   20 CONTINUE
      END
