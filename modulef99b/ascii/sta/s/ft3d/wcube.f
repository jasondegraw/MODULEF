      SUBROUTINE WCUBE(C)
      REAL C
C     C;TAILLE DE L"ARETE DU CUBE
C
      REAL S(2,4),D(3)
      INTEGER I,J

      DO 1 I=1,4
      DO 1 J=1,2
1     S(J,I)=0.
      S(1,2)=C
      S(1,3)=C
      S(2,3)=C
      S(2,4)=C
      D(1)=0.
      D(2)=0.
      D(3)=1.
      CALL WPRISM(S,4,D,C,3,.TRUE.)
      END
