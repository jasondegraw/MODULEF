      SUBROUTINE RENFRD(X,X1,ADRES,NDL,NOE,NSECM)
C ------------------------------------------------
C
C                S.P. RENFRD
C -------------------------------------------------
C
C   VERSION DOUBLE PRECISION DU SP RENFRR (MEME BUT ET PARAMETRE)
C *****************************************************************
C   D STEER
C *****************************************************************
C
      INTEGER ADRES
      DOUBLE PRECISION X,X1
      DIMENSION ADRES(*),NDL(*)
      DIMENSION X(NSECM,*),X1(NSECM,*)
C
C
      K1=0
      DO 30 NS=1,NSECM
      DO 30 I=1,NOE
      K=ADRES(I)
      NDG=NDL(I)
      DO 30 J=1,NDG
      X1(NS,K1+1)=X(NS,K+J)
      K1=K1+1
   30 CONTINUE
      END
