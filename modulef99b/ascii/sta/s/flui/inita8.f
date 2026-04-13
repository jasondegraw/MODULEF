      SUBROUTINE INITA8 (U,N)
C --------------------------------------------------------
C  PROGRAMMEUR : F HECHT INRIA 1985
C ----------------------------------------------------------------------
      DOUBLE PRECISION U
      DIMENSION U(N)
      DO 10 I=1,N
       U(I)=0.D0
   10  CONTINUE
      END
