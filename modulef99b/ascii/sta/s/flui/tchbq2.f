      SUBROUTINE TCHBQ2 (C,F,NPI,CHBASE,ILBASE,ICBASE,DJ,DX,DY)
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
C        DJ
C        DX
C        DY
C         CHBASE,ILBASE,ICBASE MATRICE MORSE DE CH DE BASE
C ======================================================================
      DIMENSION C(2,*),F(31,NPI),CHBASE( *),ILBASE( *),ICBASE( *)
      DIMENSION DX(9,*),DY(9,*),DJ(NPI),AX(16),AY(16)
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
    3  STOP 'SP: TCHBQ2 3 ,ERREUR'
    4  XT(I)=-XT(I)
       YT(I)=-YT(I)
   10 CONTINUE
      CALL DQ2DRO (C,F,NPI,A,DX,DY,DJ)
C
      ILBASE(1)=0
      IALC=1
      IPPT1=64
      DO 50 J=1,4
       IPP0=ILBASE(IALC)
       IPP1=IPP0+6
       IPP2=IPP1+5
       IPP3=IPP2+5
       ILBASE(IALC+1)=IPP1
       ILBASE(IALC+2)=IPP2
       ILBASE(IALC+3)=IPP3
       IPPT=IPPT1
       IPPT1=IPPT+4
       ILBASE(13+J)=IPPT1
       IALC=IALC+3
       I=I1(J)
       JP=P(J)
       JA=J+4
       JB=JP+4
       K=I+1
       KKA=JA+JA
       KKB=JB+JB
       KK=J+J
C
       ICBASE(IPP0+1)=KKA-1
       CHBASE(IPP0+1)= XN(J)
       ICBASE(IPP0+2)=KKA
       CHBASE(IPP0+2)= YN(J)
       ICBASE(IPP0+3)=KKB-1
       CHBASE(IPP0+3)=-XN(JP)
       ICBASE(IPP0+4)=KKB
       CHBASE(IPP0+4)=-YN(JP)
C
       ICBASE(IPP1+1)=KK -1
       CHBASE(IPP1+1)=1.D0
       ICBASE(IPP1+2)=KKA-1
       CHBASE(IPP1+2)=-.25D0
       ICBASE(IPP1+3)=KKB-1
       CHBASE(IPP1+3)=-.25D0
C
       ICBASE(IPP2+1)=KK
       CHBASE(IPP2+1)=1.D0
       ICBASE(IPP2+2)=KKA
       CHBASE(IPP2+2)=-.25D0
       ICBASE(IPP2+3)=KKB
       CHBASE(IPP2+3)=-.25D0
C
       ICBASE(IPPT+1)=KKA-1
       CHBASE(IPPT+1)=XT(J)
       ICBASE(IPPT+2)=KKA
       CHBASE(IPPT+2)=YT(J)
C
       AX(I)=A(J,1)-.25*(A(JA,1)+A(JB,1))
       AY(I)=A(J,3)-.25*(A(JA,3)+A(JB,3))
       AX(K)=A(J,2)-.25*(A(JA,2)+A(JB,2))
       AY(K)=A(J,4)-.25*(A(JA,4)+A(JB,4))
       I=IN(J)
       AX(I)=A(JA,1)*XN(J)+A(JA,2)*YN(J)-A(JB,1)*XN(JP)-A(JB,2)*YN(JP)
       AY(I)=A(JA,3)*XN(J)+A(JA,4)*YN(J)-A(JB,3)*XN(JP)-A(JB,4)*YN(JP)
       I=IT(J)
       AX(I)=A(JA,1)*XT(J)+A(JA,2)*YT(J)
       AY(I)=A(JA,3)*XT(J)+A(JA,4)*YT(J)
   50 CONTINUE
       DO 60 I=1,16
        IPP=ILBASE(I+1)
        ICBASE(IPP-1)=17
        CHBASE(IPP-1)=AX(I)
        ICBASE(IPP  )=18
        CHBASE(IPP  )=AY(I)
   60   CONTINUE
      END
