      SUBROUTINE QUAD
C
C         PURPOSE
C
C         TO COMPUTE THE COORDINATES OF INTEGRATING POINTS.A 16 POINTS
C         GAUSSIAN QUADRATURE FORMULA IS USED
C
C         USAGE
C
C         CALL QUAD
C
C         INPUT PARAMETERS
C
C         XA,YA  - COORDINATES OF THE VERTICES OF THE CURRENT ELEMENT
C         THEY ARE IN A LABELLED COMMON STATEMENT
C         COMMON/THELA0/ N2(18),XA(3),YA(3),N(994)
C
C         OUTPUT PARAMETERS
C
C         XQ,YQ  - COORDINATES OF THE INTEGRATING POINTS
C         W      - WEIGHTS OF THE QUADRATURE FORMULA
C         THEY ARE IN A LABELLED COMMON STATEMENT
C         COMMON/THELA2/ N1(392),XQ(16),YQ(16),W(16)
C
C         SUBROUTINES AND FUNCTIONS SUBPROGRAM REQUIRED
C
C         NONE
C
C**********************************************************************
C
C         PROGRAMMERS - C. CHINOSI - G.SACCHI - T.SCAPOLLA
C                       DIPARTIMENTO DI MATEMATICA DELL' UNIVERSITA'
C                       AND  I.A.N.-C.N.R. PAVIA - ITALIA
C                       JANUARY 1990
C
C**********************************************************************
      DOUBLE PRECISION XQ,YQ,W,XA,YA,P1,Q1,Q2,Q3,R1,R2,R3
     &                ,S1,S2,S3,T1,T2,T3,W1,W2,W3,W4,W5
      COMMON/THELA0/ N1(18),XA(3),YA(3),N(994)
      COMMON/THELA2/ N2(392),XQ(16),YQ(16),W(16)
C
C     -----------------------
      P1=1./3.
      Q1=8.141482341455413D-2
      Q2=4.592925882927229D-1
      Q3=1.-Q1-Q2
      R1=8.989055433659379D-1
      R2=5.054722831703103D-2
      R3=1.-R1-R2
      S1=6.588613844964797D-1
      S2=1.705693077517601D-1
      S3=1.-S1-S2
      T1=8.394777409957211D-3
      T2=7.284923929554041D-1
      T3=1.-T1-T2
C     -----------------------
      W1=1.443156076777862D-1
      W2=9.50916342672850D-2
      W3=3.245849762319813D-2
      W4=1.032173705347184D-1
      W5=2.72303141744349D-2
C     -----------------------
      XQ(1)=P1*(XA(1)+XA(2)+XA(3))
      YQ(1)=P1*(YA(1)+YA(2)+YA(3))
      XQ(2)=Q1*XA(1)+Q2*XA(2)+Q3*XA(3)
      XQ(3)=Q2*XA(1)+Q3*XA(2)+Q1*XA(3)
      XQ(4)=Q3*XA(1)+Q1*XA(2)+Q2*XA(3)
      YQ(2)=Q1*YA(1)+Q2*YA(2)+Q3*YA(3)
      YQ(3)=Q2*YA(1)+Q3*YA(2)+Q1*YA(3)
      YQ(4)=Q3*YA(1)+Q1*YA(2)+Q2*YA(3)
C
      XQ(5)=R1*XA(1)+R2*XA(2)+R3*XA(3)
      XQ(6)=R2*XA(1)+R3*XA(2)+R1*XA(3)
      XQ(7)=R3*XA(1)+R1*XA(2)+R2*XA(3)
      YQ(5)=R1*YA(1)+R2*YA(2)+R3*YA(3)
      YQ(6)=R2*YA(1)+R3*YA(2)+R1*YA(3)
      YQ(7)=R3*YA(1)+R1*YA(2)+R2*YA(3)
C
      XQ(8)=S1*XA(1)+S2*XA(2)+S3*XA(3)
      XQ(9)=S2*XA(1)+S3*XA(2)+S1*XA(3)
      XQ(10)=S3*XA(1)+S1*XA(2)+S2*XA(3)
      YQ(8)=S1*YA(1)+S2*YA(2)+S3*YA(3)
      YQ(9)=S2*YA(1)+S3*YA(2)+S1*YA(3)
      YQ(10)=S3*YA(1)+S1*YA(2)+S2*YA(3)
C
      XQ(11)=T1*XA(1)+T2*XA(2)+T3*XA(3)
      XQ(12)=T2*XA(1)+T3*XA(2)+T1*XA(3)
      XQ(13)=T3*XA(1)+T1*XA(2)+T2*XA(3)
      YQ(11)=T1*YA(1)+T2*YA(2)+T3*YA(3)
      YQ(12)=T2*YA(1)+T3*YA(2)+T1*YA(3)
      YQ(13)=T3*YA(1)+T1*YA(2)+T2*YA(3)
C
      XQ(14)=T1*XA(1)+T3*XA(2)+T2*XA(3)
      XQ(15)=T2*XA(1)+T1*XA(2)+T3*XA(3)
      XQ(16)=T3*XA(1)+T2*XA(2)+T1*XA(3)
      YQ(14)=T1*YA(1)+T3*YA(2)+T2*YA(3)
      YQ(15)=T2*YA(1)+T1*YA(2)+T3*YA(3)
      YQ(16)=T3*YA(1)+T2*YA(2)+T1*YA(3)
C     --------------------
      W(1)=W1
      DO 10 I=2,4
      W(I)=W2
      W(I+3)=W3
      W(I+6)=W4
      W(I+9)=W5
      W(I+12)=W5
 10   CONTINUE
      RETURN
      END
