      SUBROUTINE ELK(XN,YN,SOL,VALX,VALY)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PURPOSE : TO EVALUATE FOR THE CLOUGH-TOCHER ELEMENT
C            1. THE BASIS FUNCTIONS ON THE CURRENT   ELEMENT
C  INPUT PARAMETERS
C        X,Y-   X,Y-COORDINATES OF THE POINTS OF THE CURRENT ELEMENT
C        SOL,VALX,VALY - OUTPUT OF SUBROUTINE TACLO
C  OUTPUT PARAMETERS
C        SLN - 30XNTOT DOUBLE PRECISION MATRIX CONTAINING THE
C        COEFFICIENTS OF THE BASIS FUNCTIONS ON THE CURRENT ELEMENT
C        IT IS IN A LABELLED COMMON STAT
C        COMMON/THELA0/I1,I2,I3,I4,A11,A12,A13,A21,A22,A23,DETER,
C        SLN(30,12),N(286)
C  SUBROUTINES AND FUNCTION SUBPROGRAM REQUIRED : DLLSQ
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMER - ** C. CHINOSI ** - LAN- PAVIA -OCTOBER -1979
C ....................................................................
      DOUBLE PRECISION A11,A12,A13,A21,A22,A23,DETER
      DOUBLE PRECISION VALX,VALY
      DOUBLE PRECISION SOL,DDA,ADDA
      DOUBLE PRECISION AA,XX,AUX,R
      DOUBLE PRECISION FB,DA,SLN ,SOLTI
      DOUBLE PRECISION COF5,DCOF5,COF6,DCOF6,COF7,DCOF7
      DIMENSION SOL(30, *),VALX( *),VALY( *)
      DIMENSION XN(*),YN(*)
      DIMENSION FB(144),DA(144),            SOLTI(30,12),T(10,10)
      DIMENSION AA(144),R(12),XX(12),IPIV(12),AUX(24)
      COMMON/THELA0/I1,I2,I3,I4,A11,A12,A13,A21,A22,A23,DETER,SLN(30,12)
     +,N(286)
   21 FORMAT(2X,G13.6)
C
C     CALCOLO DELLE FUNZIONI DI BASE SUL TRIANGOLO K QUALUNQUE
C
      NTOT=12
      NN=12
      NNN=NN*NN
      CXC5=YN(3)-YN(2)
      CXC6=YN(1)-YN(3)
      CXC7=YN(2)-YN(1)
      CYC5=XN(2)-XN(3)
      CYC6=XN(3)-XN(1)
      CYC7=XN(1)-XN(2)
      Z=0.
      IS5=ISIGNO(CXC5,CYC5,Z)
      IS6=ISIGNO(CXC6,CYC6,Z)
      IS7=ISIGNO(CXC7,CYC7,Z)
      C1C5=IS5*CXC5
      C1C6=IS6*CXC6
      C1C7=IS7*CXC7
      C2C5=IS5*CYC5
      C2C6=IS6*CYC6
      C2C7=IS7*CYC7
      COF5=C1C5*C1C5+C2C5*C2C5
      COF6=C1C6*C1C6+C2C6*C2C6
      COF7=C1C7*C1C7+C2C7*C2C7
      DCOF5=DSQRT(COF5)
      DCOF6=DSQRT(COF6)
      DCOF7=DSQRT(COF7)
      B11=A22/DETER
      B22=A11/DETER
      B12=-A12/DETER
      B21=-A21/DETER
      B13=(A12*A23-A22*A13)/DETER
      B23=(A21*A13-A11*A23)/DETER
      CC5=B11    *C1C5+B12    *C2C5
      CC6=B11    *C1C6+B12    *C2C6
      CC7=B11    *C1C7+B12    *C2C7
      CCD5=B21    *C1C5+B22    *C2C5
      CCD6=B21    *C1C6+B22    *C2C6
      CCD7=B21    *C1C7+B22    *C2C7
      NNTOT=NTOT*NTOT
      DO 41 K=1,NNTOT
   41 FB(K)=0.D0
      FB(1)=1.D0
      FB(53)=1.D0
      FB(105)=1.D0
      DO 2 I=2,10,4
      II=(I-1)*NTOT+I
      II1=I*NTOT+I
      I1I=(I-1)*NTOT+I+1
      I1I1=I*NTOT+I+1
      FB(II)=B11
      FB(II1)=B21
      FB(I1I)=B12
      FB(I1I1)=B22
    2 CONTINUE
      FB( 12)=VALY( 8)*CCD6
      FB( 36)=VALY( 9)*CCD6
      I=0
      DO 50 J=1,7
      II=I*NTOT+4
      FB(II)=VALX(J)*CC5+VALY(J)*CCD5
      I=I+1
   50 CONTINUE
      FB( 56)=VALX( 8)*CC7
      FB( 68)=VALX( 9)*CC7
      FB(92)=CCD7
      FB(104)=VALX(10)*CC7
      FB(108)=VALY(10)*CCD6
      FB(116)=VALX(11)*CC7
      FB(132)=VALY(11)*CCD6
      FB(144)=CC6
      DO 25 I=1,NNN
   25 AA(I)=0.D0
      DO 26 I=1,NN
      XX(I)=0.D0
   26 IPIV(I)=0
      NN2=2*NN
      DO 27 I=1,NN2
   27 AUX(I)=0.D0
      EPS=1.E-6
      DO 22 J=1,NTOT
      DO 23 I=1,NTOT
      R(I)=0.D0
      IF(I.EQ.J)R(I)=1.D0
   23 CONTINUE
      DO 24 I=1,NNTOT
   24 AA(I)=FB(I)
      N1=1
      CALL DLLSQ(AA,R,NTOT,NTOT,N1,XX,IPIV,EPS,IER,AUX)
      DO 28 I=1,NTOT
      IJ=(J-1)*NTOT+I
      DA(IJ)=XX(I)
      DDA=DA(IJ)
      ADDA=DABS(DDA)
      IF(ADDA.LT.1.D-16)DA(IJ)=0.D0
   28 CONTINUE
   22 CONTINUE
      DO 33 I=1,NTOT
      I4=3*NTOT
      I8 = 7*NTOT
      I12=11*NTOT
      DA(I4+I)=DA(I4+I)*DCOF5
      DA(I8+I)=DA(I8+I)*DCOF7
      DA(I12+I)=DA(I12+I)*DCOF6
   33 CONTINUE
      E=B11
      F=B12
      G=B13
      P=B21
      Q=B22
      V=B23
      NCOE=10
      DO 55 I=1,NCOE
      DO 55 J=1,NCOE
   55 T(I,J)=0.
      T(1,1)=1.
      T(2,1)=G
      T(3,1)=V
      T(4,1)=G*G
      T(5,1)=G*V
      T(6,1)=V*V
      T(7,1)=G*G*G
      T(8,1)=V*V*V
      T(9,1)=V*G*G
      T(10,1)=V*V*G
      DEP0=E
      DEP1=P
      DEP2=F
      DEP3=Q
      DO 56 IND=1,2
      I=IND+1
      T(2,I)=E
      T(3,I)=P
      T(4,I)=2.*E*G
      T(5,I)=E*V+P*G
      T(6,I)=2.*P*V
      T(7,I)=3.*G*G*E
      T(8,I)=3.*P*V*V
      T(9,I)=P*G*G+2.*E*G*V
      T(10,I)=E*V*V+2.*P*V*G
      J=(IND+1)*2
      T(4,J)=E*E
      T(5,J)=E*P
      T(6,J)=P*P
      T(7,J)=3.*E*E*G
      T(8,J)=3.*P*P*V
      T(9,J)=2.*E*P*G+E*E*V
      T(10,J)=2.*E*P*V+P*P*G
      K=IND+6
      T(7,K)=E*E*E
      T(8,K)=P*P*P
      T(9,K)=P*E*E
      T(10,K)=E*P*P
      L=IND+8
      T(7,L)=3.*E*E*F
      T(8,L)=3.*P*P*Q
      T(9,L)=2.*P*E*F+E*E*Q
      T(10,L)=2.*E*P*Q+P*P*F
      E=F
      P=Q
      F=DEP0
      Q=DEP1
   56 CONTINUE
      E=DEP0
      P=DEP1
      F=DEP2
      Q=DEP3
      T(4,5)=2.*E*F
      T(5,5)=E*Q+P*F
      T(6,5)=2.*P*Q
      T(7,5)=6.*E*F*G
      T(8,5)=6.*P*Q*V
      T(9,5)=2.*P*F*G+2.*E*Q*G+2.*E*F*V
      T(10,5)=2.*E*Q*V+2.*P*F*V+2.*P*Q*G
      DO 51 J=1,NTOT
      DO 52 IND=1,3
      DO 54 I=1,10
      II=I+(IND-1)*10
      SUM=0.
      DO 53 K=1,10
      KK=K+(IND-1)*10
   53 SUM=SUM+T(K,I)*SOL(KK,J)
   54 SOLTI(II,J)=SUM
   52 CONTINUE
   51 CONTINUE
      NN1=30
      DO 35 J=1,NTOT
      DO 36 I=1,NN1
      SUM=0.
      DO 37 K=1,NTOT
      KJ=(J-1)*NTOT+K
   37 SUM=SUM+DA(KJ)*SOLTI(I,K)
   36 SLN (I,J)=SUM
   35 CONTINUE
      END
