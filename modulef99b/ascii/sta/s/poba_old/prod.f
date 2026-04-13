      SUBROUTINE PROD(A,B,C,D,E,F,S)
      DOUBLE PRECISION A,B,C,D,E,F,S
      S=(A*D+B*E)*2.+(A*E+D*B)+((A+B)*F+(D+E)*C)*4.+C*F*12.
      S=S/24.
      END
