      SUBROUTINE INITCO(C)
C     INITIALISE LES COEFFICIENTS DES DERIVEES DES FCTS DE BASE
C
      DOUBLE PRECISION C(13,3, *)
      INTEGER P(10)
      DATA P/3,1,2,5,6,4,9,7,8,10/
C
      DO 20 I=1,13
      DO 21 J=1,3
      DO 22 K=1,10
   22 C(I,J,K)=0.D0
   21 CONTINUE
   20 CONTINUE
C
      DO 1 I=1,3
      DO 2 J=7,9
    2 C(1,I,J)=4.D0
      C(1,I,10)=-3.D0
    1 CONTINUE
C
      C(2,1,2)=3./2.
      C(2,1,3)=3.
      C(2,1,4)=-3.
      C(2,1,5)=-6.
      C(2,1,7)=4.
      C(2,1,10)=-1.
      C(2,2,1)=-3./2.
      C(2,2,4)=3.
      C(2,3,1)=-3.
      C(2,3,5)=6.
C
      DO 3 I=1,3
      DO 4 J=1,10
      C(3,I,J)=C(2,P(I),P(J))
    4 CONTINUE
    3 CONTINUE
C
      DO 5 I=1,3
      DO 6 J=1,10
      C(4,I,J)=C(3,P(I),P(J))
    6 CONTINUE
    5 CONTINUE
C
      C(5,1,7)=-8
      C(5,1,8)=-4
      C(5,1,9)=-4
      C(5,1,10)=4.
      C(5,2,7)=-4
      C(5,3,7)=-4.
C
      DO 7 I=1,3
      DO 8 J=1,10
      C(7,I,J)=C(5,P(I),P(J))
    8 CONTINUE
    7 CONTINUE
C
      DO 9 I=1,3
      DO 10 J=1,10
      C(9,I,J)=C(7,P(I),P(J))
   10 CONTINUE
    9 CONTINUE
C
      C(6,1,2)=-12
      C(6,1,4)=24
      C(6,1,8)=4.
      C(6,2,1)=12
      C(6,2,4)=-24
      C(6,2,7)=4.
C
      DO 11 I=1,3
      DO 12 J=1,10
      C(8,I,J)=C(6,P(I),P(J))
   12 CONTINUE
   11 CONTINUE
C
      DO 13 I=1,3
      DO 14 J=1,10
      C(10,I,J)=C(8,P(I),P(J))
   14 CONTINUE
   13 CONTINUE
C
      C(11,1,3)=-27./2.
      C(11,1,5)=27.
      C(11,3,1)=27./2.
      C(11,3,5)=-27.
C
      DO 17 I=1,3
      DO 18 J=1,10
      C(12,I,J)=C(11,P(I),P(J))
   18 CONTINUE
   17 CONTINUE
C
      DO 19 I=1,3
      DO 15 J=1,10
      C(13,I,J)=C(12,P(I),P(J))
   15 CONTINUE
   19 CONTINUE
C
      END
