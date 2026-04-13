      SUBROUTINE PERMR(A,N,M,LA,LB)
C**********************************************************************
C
C         PROGRAMMERS - C. CHINOSI - G.SACCHI - T.SCAPOLLA
C                       JANUARY 1990
C**********************************************************************
      DOUBLE PRECISION A,SAVE
      DIMENSION A(*)
      LAJ=LA-N
      LBJ=LB-N
      DO 3 J=1,M
      LAJ=LAJ+N
      LBJ=LBJ+N
      SAVE=A(LAJ)
      A(LAJ)=A(LBJ)
 3    A(LBJ)=SAVE
      RETURN
      END
