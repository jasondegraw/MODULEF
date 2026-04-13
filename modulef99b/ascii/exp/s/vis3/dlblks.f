      SUBROUTINE DLBLKS (NAME,NBC)
C ----------------------------------------------------------------------
C PROGRAMMEUR : A. MARROCCO - INRIA - AVRIL 85
      CHARACTER*(*) NAME
      INTEGER NBC
      INTEGER I,K,J,LL
      LL=LEN(NAME)
      I=0
   10 I=I+1
      K=INDEX(NAME(I:LL),' ')
      IF(K.EQ.0) K = LL-I+2
      IF(K.EQ.1.AND.I.LT.LL) GOTO 10
      NBC=K-1
      I=I-1
      DO 20 J=1,NBC
       NAME(J:J)=NAME(J+I:J+I)
   20 CONTINUE
      END
