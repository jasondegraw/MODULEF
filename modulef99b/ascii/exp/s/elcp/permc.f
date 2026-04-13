      SUBROUTINE PERMC(A,N,LA,LB)
C**********************************************************************
C
C         PROGRAMMERS - C. CHINOSI - G.SACCHI - T.SCAPOLLA
C                       JANUARY 1990
C
C**********************************************************************
      DOUBLE PRECISION A,SAVE
      DIMENSION A(*)
      ILA=N*(LA-1)
      ILB=N*(LB-1)
      DO 3 I=1,N
      ILA=ILA+1
      ILB=ILB+1
      SAVE=A(ILA)
      A(ILA)=A(ILB)
 3    A(ILB)=SAVE
      RETURN
      END
