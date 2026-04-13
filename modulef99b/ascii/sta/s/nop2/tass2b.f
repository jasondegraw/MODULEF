      SUBROUTINE TASS2B(NSIMP,NVOIS,NE,CENTRE,RAYON)
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : ELIMINE LES SIMPLEXES SUPERFLUS DONT LE SOMMET 1 EST < 0
C   ---   MET A JOUR NE NSIMP NVOIS CENTRE ET RAYON
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : JD B PL G  INRIA 1988
C   ..............................................................
      INTEGER NSIMP(3,*),NVOIS(3,*)
      REAL CENTRE(2,*),RAYON(*)
C
      IEL = 1
    1 CONTINUE
      IF ( IEL .GT. NE ) RETURN
      IF ( NSIMP(1,IEL) .LE. 0 ) THEN
         NSIMP(1,IEL) = 0
         CALL TASLO2(NSIMP,NVOIS,CENTRE,RAYON,NE,IEL)
      END IF
      IEL = IEL + 1
      GO TO 1
      END
