      SUBROUTINE AIGUN3(NP,COORE,COORS,POINT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   :  COMPACTER COORE DANS COORS
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P.L. GEORGE  1991
C  ...................................................................
      INTEGER POINT(*),NP,IP
      REAL COORE(2,*),COORS(2,*)
C
      DO 10 I=1,NP
         IP = POINT(I)
         IF ( IP .NE. 0 ) THEN
            COORS(1,IP) = COORE(1,I)
            COORS(2,IP) = COORE(2,I)
         END IF
   10 CONTINUE
      END
