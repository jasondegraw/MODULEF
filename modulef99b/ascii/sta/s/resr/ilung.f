      SUBROUTINE ILUNG(L,IRIG,N,IND,NORD)
C **********************************************************************
C
C     L(I) = LENGTH OF THE I-TH BLOCK OF MATRIX A.
C     IRIG(L(I)+...+L(I-1)+J) = ROW OF MATRIX A WHICH FORMS THE J-TH
C     ROW OF BLOCK I . WE SUPPOSE L(0)=0 AND J = 1,...,L(I)
C     N  IS  THE NUMBER OF THE BLOCKS OF MATRIX A.
C     IND  PARAMETER WHICH STATES IF THE LENGTHS OF THE BLOCKS AND
C     THE ROWS OF EACH BLOCK ARE SUPPLIED BY DATA CARDS OR BY THE SUBPRO
C     NORD ORDER OF THE MATRIX A .
C
C **********************************************************************
      DIMENSION L(*),IRIG(*)
      IF(IND.LT.10) GOTO 1
      CALL LECTUT(1,L,N)
      GOTO 2
    1 DO 3 I=1,N
    3 L(I)=NORD/2
      IF((NORD/2)*2.NE.NORD) L(1)=L(1)+1
    2 NTOT=0
      DO 4 K=1,N
    4 NTOT=NTOT+L(K)
      IF(IND.EQ.0.OR.IND.EQ.10) GOTO 5
      CALL LECTUT(1,IRIG,NTOT)
      RETURN
    5 LT=L(1)
      DO 6 J=1,LT
    6 IRIG(J)=2*J-1
      LT1=LT+1
      DO 7 J=LT1,NORD
      JVER=J-LT
    7 IRIG(J)=2*JVER
      END
