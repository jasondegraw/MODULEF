      SUBROUTINE CAUTAV(M,B4,X,NDIM,NPO,IA,TAR,NARE)
C ----------------------------------------------------------------------
C PROGRAMMEUR :      B. CARDOT  INRIA
C ----------------------------------------------------------------------
      DIMENSION B4(*)
      DIMENSION X(NPO,NDIM),TAR(*),NOE(9),M(*)
C
      DO 5 I=1,9
    5   NOE(I)=M(IA+6+I)
      NAP1=NARE+1
      IF(NARE.EQ.4) NAP1=1
      X1=(X(NARE,1)-X(NAP1,1))
      X2=(X(NARE,2)-X(NAP1,2))
      TAR(1)=(B4(2*NOE(NARE)-1)*X1+B4(2*NOE(NARE))*X2)
     +/SQRT(X1*X1+X2*X2)
      TAR(2)=(B4(2*NOE(NAP1)-1)*X1+B4(2*NOE(NAP1))*X2)
     +/SQRT(X1*X1+X2*X2)
      TAR(3)=(B4(2*NOE(NARE+4)-1)*X1+B4(2*NOE(NARE+4))*X2)
     +/SQRT(X1*X1+X2*X2)
      END
