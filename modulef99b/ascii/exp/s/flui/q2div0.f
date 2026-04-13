      SUBROUTINE Q2DIV0 (C,F,NPI,D,DJ,VX,VY)
C --------------------------------------------------------
C  PROGRAMMEUR : F HECHT INRIA 1985
C ----------------------------------------------------------------------
      IMPLICIT DOUBLE PRECISION (A-H,O-Z)
C ======================================================================
C     IN:
C        C    COORDONNEES DES SOMMETS DE L''ELEMENT
C        F    FORMULE INTEGRATION CF (O7PREP)
C        NPI  NB POINTS D''INTEGRATIONS NUMERIQUE
C     OUT:
C        D
C        VX     VALEUR DES COMPOSANTES EN X DES 16 FONCTIONS DE BASE
C        VY     VALEUR DES COMPOSANTES EN Y DES 16 FONCTIONS DE BASE
C        DJ     JACOBIEN AU POINTS D''INTEGRATION
C ======================================================================
      DIMENSION C(2,*),F(31,NPI),D(16,4,NPI),VX(16,NPI),VY(16,NPI)
      DIMENSION DX(9,16),DY(9,16),DJ(NPI),AX(16),AY(16)
      DIMENSION I1(4),IN(4),IT(4)
      DIMENSION XN(4),YN(4),XT(4),YT(4),A(8,4)
      INTEGER P(4),P1(4)
      DATA P,P1/4,1,2,3,2,3,4,1/
      DATA I1/2,5,8,11/
      DATA IN/1,4,7,10/
      DATA IT/13,14,15,16/
      DO 10 I=1,4
       DDX=C(1,P1(I))-C(1,I)
       DDY=C(2,P1(I))-C(2,I)
       DD2=DDX*DDX+DDY*DDY
       COE=1.5/DD2
       DD=SQRT(DD2)
       XN(I)=-DDY*COE
       YN(I)= DDX*COE
       XT(I)=DDX/DD
       YT(I)=DDY/DD
       IF(XT(I)) 4,2,10
    2  IF(YT(I)) 4,3,10
    3  STOP
    4  XT(I)=-XT(I)
       YT(I)=-YT(I)
   10 CONTINUE
      CALL DQ2DRO (C,F,NPI,A,DX,DY,DJ)
      DO 50 J=1,4
       I=I1(J)
       JP=P(J)
       JA=J+4
       JB=JP+4
       K=I+1
       JJ=JA
       JJA=JA+4
       JJB=JB+4
       AX(I)=A(J,1)-.25*(A(JA,1)+A(JB,1))
       AY(I)=A(J,3)-.25*(A(JA,3)+A(JB,3))
       AX(K)=A(J,2)-.25*(A(JA,2)+A(JB,2))
       AY(K)=A(J,4)-.25*(A(JA,4)+A(JB,4))
       DO 20 IP=1,NPI
        VX(I,IP)=F(JJ,IP)-.25*(F(JJA,IP)+F(JJB,IP))
        VY(I,IP)=0.
        VX(K,IP)=0.
        VY(K,IP)=VX(I,IP)
        D(I,1,IP)=DX(J,IP)-.25*(DX(JA,IP)+DX(JB,IP))
        D(I,2,IP)=DY(J,IP)-.25*(DY(JA,IP)+DY(JB,IP))
        D(I,3,IP)=0.
        D(I,4,IP)=0.
        D(K,1,IP)=0.
        D(K,2,IP)=0.
        D(K,3,IP)=D(I,1,IP)
   20   D(K,4,IP)=D(I,2,IP)
       I=IN(J)
       AX(I)=A(JA,1)*XN(J)+A(JA,2)*YN(J)-A(JB,1)*XN(JP)-A(JB,2)*YN(JP)
       AY(I)=A(JA,3)*XN(J)+A(JA,4)*YN(J)-A(JB,3)*XN(JP)-A(JB,4)*YN(JP)
       DO 30 IP=1,NPI
        VX(I,IP)=XN(J)*F(JJA,IP)-XN(JP)*F(JJB,IP)
        VY(I,IP)=YN(J)*F(JJA,IP)-YN(JP)*F(JJB,IP)
        D(I,1,IP)=XN(J)*DX(JA,IP)-XN(JP)*DX(JB,IP)
        D(I,2,IP)=XN(J)*DY(JA,IP)-XN(JP)*DY(JB,IP)
        D(I,3,IP)=YN(J)*DX(JA,IP)-YN(JP)*DX(JB,IP)
   30   D(I,4,IP)=YN(J)*DY(JA,IP)-YN(JP)*DY(JB,IP)
       I=IT(J)
       AX(I)=A(JA,1)*XT(J)+A(JA,2)*YT(J)
       AY(I)=A(JA,3)*XT(J)+A(JA,4)*YT(J)
       DO 40 IP=1,NPI
        VX(I,IP)=XT(J)*F(JJA,IP)
        VY(I,IP)=YT(J)*F(JJA,IP)
        D(I,1,IP)=XT(J)*DX(JA,IP)
        D(I,2,IP)=XT(J)*DY(JA,IP)
        D(I,3,IP)=YT(J)*DX(JA,IP)
   40   D(I,4,IP)=YT(J)*DY(JA,IP)
   50 CONTINUE
      DO 60 IP=1,NPI
       DO 60 I=1,16
        VX(I,IP)=VX(I,IP)+AX(I)*F(13,IP)
        VY(I,IP)=VY(I,IP)+AY(I)*F(13,IP)
        D(I,1,IP)=D(I,1,IP)+AX(I)*DX(9,IP)
        D(I,2,IP)=D(I,2,IP)+AX(I)*DY(9,IP)
        D(I,3,IP)=D(I,3,IP)+AY(I)*DX(9,IP)
   60   D(I,4,IP)=D(I,4,IP)+AY(I)*DY(9,IP)
      END
