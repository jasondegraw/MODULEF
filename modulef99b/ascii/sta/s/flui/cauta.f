      SUBROUTINE CAUTA(M,B4,X,NDIM,NPO,IA,TAR,NARE)
C ----------------------------------------------------------------------
C PROGRAMMEUR :      DSTEER  INRIA
C ----------------------------------------------------------------------
      DOUBLE PRECISION B4(*)
      DIMENSION X(NPO,NDIM),TAR(*),NOE(6),M(*)
C
      DO 5 I=1,6
    5   NOE(I)=M(IA+6+I)
      NAP1=NARE+1
      IF(NARE.EQ.3) NAP1=1
      X1=(X(NARE,1)-X(NAP1,1))
      X2=(X(NARE,2)-X(NAP1,2))
      TAR(1)=(B4(2*NOE(NARE+3)-1)*X1+B4(2*NOE(NARE+3))*X2)
     +/SQRT(X1*X1+X2*X2)
      TAR(1)=-TAR(1)
      END
