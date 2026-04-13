      SUBROUTINE ADIBLK(B1,C1,BMM,CMM,BVV,B2,CVM,N,AMV,A1,K,NN,IN1,INK)
C   *******************************************************************
C                  SUBROUTINE ADIBLK
C
C   BUT:  FACTORIZATION D UNE MATRICE TRIDIAGONALE PAR BLOCS
C   ---   POUR LE MODULE ADIMFE
C
C   *******************************************************************
C   PROGRAMMEURS: L.D.MARINI - P.PIETRA
C                 IAN-CNR, PAVIA  MARS 1986
C   *******************************************************************
      DIMENSION B1(*),C1(*),BMM(*),CMM(*),BVV(*),B2(*),CVM(*),
     +          AMV(*),A1(*)
      DO 2 J=1,NN
      IR=(J-1)*K
      IV=(J-1)*N
      BMM(IR+1)=1./B1(IR+1)
      CMM(IR+1)=C1(IR+1)*BMM(IR+1)
      BVV(IV+1)=1./(B2(IV+1)+BMM(IR+1)*6.*(1-IN1))
      CVM(IR+1)=BVV(IV+1)*(1.+CMM(IR+1))
      AMV(IR+2)=-6.-A1(IR+2)*BMM(IR+1)*6.*(1-IN1)
      DO 1 I=2,N
      BMM(IR+I)=1./(B1(IR+I)-A1(IR+I)*CMM(IR+I-1)-AMV(IR+I)*CVM(IR+I-1))
      CMM(IR+I)=C1(IR+I)*BMM(IR+I)
      BVV(IV+I)=1./(B2(IV+I)+BMM(IR+I)*6.)
      CVM(IR+I)=BVV(IV+I)*(1.+CMM(IR+I))
      AMV(IR+I+1)=-6.-A1(IR+I+1)*BMM(IR+I)*6.
    1 CONTINUE
      AMV(IR+K)=-6.*(1-INK)-6.*A1(IR+K)*BMM(IR+N)
      BMM(IR+K)=1./(B1(IR+K)-A1(IR+K)*CMM(IR+N)-AMV(IR+K)*CVM(IR+N))
    2 CONTINUE
      END
