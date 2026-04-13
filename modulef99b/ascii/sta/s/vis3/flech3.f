      SUBROUTINE FLECH3(X,Y,Z,U,V,W,TYPE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACER UNE FLECHE DANS UN ESPACE 3D
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ENTREE :
C  ------
C     X,Y,Z : POINT D'APLICATION
C     U,V,W : VECTEUR DIRECTEUR
C     TYPE  : OPTION DE TRACE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : ARDESHIR GOLGOLAB   INRIA AOUT-1987
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      INTEGER TYPE,CFAC,CCONT
      REAL FLDX,FLDY,FNORME
      REAL XX(3),YY(3),ZZ(3)
      REAL P3(3),Q3(3),C1(3),C2(3),C3(3),C4(3)
      REAL PI
      PARAMETER(PI=3.141592653)
      REAL ATANG
      EXTERNAL ATANG
      INTEGER COULRF
      EXTERNAL COULRF
C
      CCONT = COULRF(-2)
      CFAC=COULRF(-2)
      CALL LIGH3(-1,-1,CCONT)
C
      GOTO ( 1 , 10,10 ) TYPE
C
    1 CONTINUE
C ---- FLECHE SANS TETE MAIS AVEC UNE QUEUE
      CALL MOV3TO(X,Y,Z)
      CALL LIN3OF(U,V,W)
      CALL TXT3D('.',1,X+U,Y+V,Z+W)
      RETURN

C     PREPARATION DES AUTRES TYPES DE FLECHES
10    CONTINUE
      FLDX=0.2
      FLDY=0.07
      FNORME = SQRT(U**2+V**2+W**2)
      CALL PUSH
      CALL ROT(2,-ATANG(W,SQRT(U**2+V**2)))
      CALL ROT(3,ATANG(V,U))
      CALL TRSL(X,Y,Z)
      CALL PREPAR
C     CONSTRUCTION DE LA FLECHE SUR L'AXE OX
      CALL MOV3TO(0.,0.,0.)
      CALL LIN3TO(FNORME,0.,0.)

      P3(1) = FNORME
      P3(2) = 0.
      P3(3) = 0.
C
      Q3(1) =  FNORME*(1.-FLDX)
      Q3(2) =  0.
      Q3(3) =  0.
C
      C1(1) = FNORME*(1.-FLDX)
      C1(2) = FNORME*FLDY
      C1(3) =  0.
C
      C2(1) = FNORME*(1.-FLDX)
      C2(2) = 0.
      C2(3) = FNORME*FLDY
C
      C3(1) =  FNORME*(1.-FLDX)
      C3(2) = -FNORME*FLDY
      C3(3) =  0.
C
      C4(1) =  FNORME*(1.-FLDX)
      C4(2) =  0.
      C4(3) = -FNORME*FLDY
C

      GOTO(2,2,3)TYPE

    2 CONTINUE
C ==== FLECHE AVEC EMBOUT CONIQUE PROPORTIONNEL A LA LONGUEUR
C     --- CONSTRUCTION DE LA FLECHE SUR L'AXE OY
C     P3,C2,C4
      XX(1)=P3(1)
      XX(2)=C2(1)
      XX(3)=C4(1)
      YY(1)=P3(2)
      YY(2)=C2(2)
      YY(3)=C4(2)
      ZZ(1)=P3(3)
      ZZ(2)=C2(3)
      ZZ(3)=C4(3)
      CALL POLY3F(XX,YY,ZZ,3,CFAC,CCONT,1)
C     P3,C1,C3
      XX(1)=P3(1)
      XX(2)=C1(1)
      XX(3)=C3(1)
      YY(1)=P3(2)
      YY(2)=C1(2)
      YY(3)=C3(2)
      ZZ(1)=P3(3)
      ZZ(2)=C1(3)
      ZZ(3)=C3(3)
      CALL POLY3F(XX,YY,ZZ,3,CFAC,CCONT,1)
      CALL PULL
      RETURN

    3 CONTINUE
C     P3,C1,C2
      XX(1)=P3(1)
      XX(2)=C1(1)
      XX(3)=C2(1)
      YY(1)=P3(2)
      YY(2)=C1(2)
      YY(3)=C2(2)
      ZZ(1)=P3(3)
      ZZ(2)=C1(3)
      ZZ(3)=C2(3)
      CALL POLY3F(XX,YY,ZZ,3,CFAC,CCONT,1)
C     P3,C2,C3
      XX(1)=P3(1)
      XX(2)=C2(1)
      XX(3)=C3(1)
      YY(1)=P3(2)
      YY(2)=C2(2)
      YY(3)=C3(2)
      ZZ(1)=P3(3)
      ZZ(2)=C2(3)
      ZZ(3)=C3(3)
      CALL POLY3F(XX,YY,ZZ,3,CFAC,CCONT,1)
C     P3,C3,C4
      XX(1)=P3(1)
      XX(2)=C3(1)
      XX(3)=C4(1)
      YY(1)=P3(2)
      YY(2)=C3(2)
      YY(3)=C4(2)
      ZZ(1)=P3(3)
      ZZ(2)=C3(3)
      ZZ(3)=C4(3)
      CALL POLY3F(XX,YY,ZZ,3,CFAC,CCONT,1)
C     P3,C4,C1
      XX(1)=P3(1)
      XX(2)=C4(1)
      XX(3)=C1(1)
      YY(1)=P3(2)
      YY(2)=C4(2)
      YY(3)=C1(2)
      ZZ(1)=P3(3)
      ZZ(2)=C4(3)
      ZZ(3)=C1(3)
      CALL POLY3F(XX,YY,ZZ,3,CFAC,CCONT,1)
      CALL PULL
      END
