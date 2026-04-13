      SUBROUTINE INICON(COOR,NP,TETE,LONGX,LONGY,LINK,NPMAX)
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : CREER L'ESPACE DE CONTROLE
C     ---
C     IN  : COOR ET NP
C     OUT : TETE ET LINK
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER TETE(0:LONGX,0:LONGY)
      INTEGER LINK(NPMAX)
      REAL COOR(2,NPMAX)
      INTEGER PRECIS
      PARAMETER(PRECIS=2**24-1)
C     ---   CONSTRUITE LA "BOITE DE CONTROLE"  ---
      DO 1 I=1,NPMAX
         LINK(I) = 0
    1 CONTINUE
      DO 2 I=0,LONGX
         DO 2 J=0,LONGY
            TETE(I,J) = 0
    2 CONTINUE
      LONGUX = ( PRECIS + 1 ) / LONGX
      LONGUY = ( PRECIS + 1 ) / LONGY
C
      DO 3 I=1,NP
         INDICX = COOR(1,I) / LONGUX
         INDICY = COOR(2,I) / LONGUY
         IF ( TETE(INDICX,INDICY) .EQ. 0 ) THEN
            TETE(INDICX,INDICY) = I
         ELSE
           LINK(I) = TETE(INDICX,INDICY)
           TETE(INDICX,INDICY) = I
         END IF
    3 CONTINUE
      END
