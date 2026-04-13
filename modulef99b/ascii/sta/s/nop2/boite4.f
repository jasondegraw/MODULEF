      SUBROUTINE BOITE4(NP,NE,COOR,NSIMP,NVOIS,CENTRE,RAYON,CADR,
     &                  RAYSC,CENSC)
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT :   CREE UN RECTANGLE CENTRE AU CENTRE DE LA SCENE ET DE
C   ---     1/2 COTE RAYSC
C           CREE LES SIMPLEXES ASSOCIES, LEURS VOISINS,CENTRES ET RAYONS
C   IN  : NP,COOR
C   OUT : NP,NE,COOR,NSIMP(3,1:2),NVOIS(3,1:2),CENTRE(2,1:2),RAYON(2)
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : PL GEORGE  INRIA 1990.
C   ....................................................................
      INTEGER NSIMP(3,*),NVOIS(3,*)
      REAL    COOR(2,*),CENTRE(2,*),RAYON(*)
C
      REAL COEF(2,2),CENSC(2)
      COMMON /COEFN/COEF
C     ------------------------------------------------------------------
C     ------      CALCUL DES 4 PREMIERS POINTS : LA BOITE       --------
C     ------      NORMALISATION EVENTUELLE                      --------
C     ------------------------------------------------------------------
      CALL ECHELI(COEF,COOR,NP,CENSC,RAYSC,CADR)
C     ------------------------------------------------------------------
C     ------      LA BOITE EST COMPOSEE DES 4 PREMIERS POINTS   --------
C     ------------------------------------------------------------------
      NSIMP(1,1) = 1
      NSIMP(2,1) = 2
      NSIMP(3,1) = 4
      NSIMP(1,2) = 2
      NSIMP(2,2) = 3
      NSIMP(3,2) = 4
      NVOIS(1,1) = 2
      NVOIS(2,1) = 0
      NVOIS(3,1) = 0
      NVOIS(1,2) = 0
      NVOIS(2,2) = 1
      NVOIS(3,2) = 0
C
      DO 1 I=1,2
         CALL BOUL2(COOR,NSIMP(1,I),CENTRE(1,I),RAYON(I))
    1 CONTINUE
C
      NE = 2
C     ------------------------------------------------------------------
C     ------            CREATION DES POINTS DU BLINDAGE             ----
C     ------------------------------------------------------------------
      CALL RAFFIN(COOR,NP)
      END
