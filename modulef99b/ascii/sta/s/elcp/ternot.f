      SUBROUTINE TERNOT(NDSM,BE,SURFAF,XV,YV)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PURPOSE : THIS SUBROUTINE EVALUATES,FOR THE CLOUGH-TOCHER ELEMENT,
C            THE RIGHT-HAND SIDE ON CURRENT ELEMENT
C  USAGE   : CALL TERNOT(NDSM,BE,SURFAF,XV,YV)
C  INPUT PARAMETERS  : NDSM - SEE SUBROUTINE ESCLOT
C  OUTPUT PARAMETERS : BE - SEE SUBROUTINE ESCLOT
C  SUBROUTINES AND FUNCTION SUBPROGRAM REQUIRED : FDB
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMER - ** C. CHINOSI ** - LAN- PAVIA -DECEMBER 1979
C ....................................................................
      DOUBLE PRECISION A11,A12,A13,A21,A22,A23,DETER,F,EFFE
      DOUBLE PRECISION SLN,SURFAF,CE
      DOUBLE PRECISION BE,XX,YY,P1
      DIMENSION BE(NDSM,*),SURFAF(*),XV(*),YV(*),F(3)
      DIMENSION CE(12),X(3),Y(3)
      COMMON/THELA0/I1,I2,I3,I4,A11,A12,A13,A21,A22,A23,DETER,SLN(30,12)
     +,N(286)
      NPI=3
      NTOT=12
      X(1)=0.5*(XV(1)+XV(2))
      Y(1)=0.5*(YV(1)+YV(2))
      X(2)=0.5*(XV(2)+XV(3))
      Y(2)=0.5*(YV(2)+YV(3))
      X(3)=0.5*(XV(1)+XV(3))
      Y(3)=0.5*(YV(1)+YV(3))
      DO 3 K=1,NDSM
      KK=(K-1)*3
      DO 4 I=1,3
    4 F(I)=SURFAF(KK+I)
      EFFE=F(1)
      F(1)=0.5*(F(2)+F(1))
      F(2)=0.5*(F(3)+F(2))
      F(3)=0.5*(EFFE+F(3))
      DO 40 I=1,NTOT
   40 CE(I)=0.D0
      DO 6 L=1,NPI
      XX=DBLE(X(L))
      YY=DBLE(Y(L))
      J1=1
      J2=3
      DO 5 KKK=1,3
      DO 50 I=J1,J2
      P=FDB(I,L,XX,YY)
      P1=DBLE(P)
      CE(I)=CE(I)+P1*F(L)
   50 CONTINUE
      J1=J1+4
      J2=J2+4
    5 CONTINUE
    6 CONTINUE
      BE(K,1)=CE(9)
      BE(K,2)=CE(10)
      BE(K,3)=CE(11)
      BE(K,4)=CE(5)
      BE(K,5)=CE(6)
      BE(K,6)=CE(7)
      BE(K,7)=CE(1)
      BE(K,8)=CE(2)
      BE(K,9)=CE(3)
      BE(K,10)=CE(8)
      BE(K,11)=CE(4)
      BE(K,12)=CE(12)
      DO 2 I=1,NTOT
    2 BE(K,I)=DETER*BE(K,I)/6.
    3 CONTINUE
      END
