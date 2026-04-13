      SUBROUTINE TASLO2(NSIMP,NVOIS,CENTRE,RAYON,NE,IEL)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TUER L'ELEMENT IEL ET METTRE L'ELEMENT NE A SA PLACE
C  ---
C  OUT : NE = NE - 1
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL.G. INRIA 1989
C  ..............................................................
      INTEGER NSIMP(3,*),NVOIS(3,*)
      REAL CENTRE(2,*),RAYON(*)
      INTEGER VOISIN(3)
C
      DO 1 I=NE,IEL+1,-1
         IF ( NSIMP(1,I) .NE. 0 ) THEN
            NEW = I
            GO TO 2
         END IF
    1 CONTINUE
      NE = IEL - 1
      RETURN
C
    2 CONTINUE
      NE = NEW
      IF ( IEL .EQ. NE ) THEN
         NE = NE - 1
         RETURN
      END IF
      IF ( NSIMP(1,NE) .GT. 0 ) THEN
         DO 3 I=1,3
            NSIMP(I,IEL) = NSIMP(I,NE)
            VOISIN(I)    = NVOIS(I,NE)
    3    CONTINUE
         DO 4 I=1,3
            NVOIS(I,IEL) = VOISIN(I)
    4    CONTINUE
         DO 6 I=1,3
            IELVOI = VOISIN(I)
            IF ( IELVOI .NE. 0 ) THEN
               DO 5 J=1,3
                  IF ( NVOIS(J,IELVOI) .EQ. NE ) THEN
                     NVOIS(J,IELVOI) = IEL
                  END IF
    5          CONTINUE
            END IF
    6    CONTINUE
         DO 7 I=1,2
            CENTRE(I,IEL) = CENTRE(I,NE)
    7    CONTINUE
         RAYON(IEL) = RAYON(NE)
         NE = NE - 1
      ELSE
         NEW = NEW - 1
         GO TO 2
      END IF
      END
