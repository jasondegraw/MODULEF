      SUBROUTINE POS3DD(P1,P2,P3,Q1,Q2,Q3,MAT)
      REAL P1(3),P2(3),P3(3),Q1(3),Q2(3),Q3(3),MAT(4,4)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++F3OU+
C  BUT : CREE MAT MATRICE QUI POSITIONNE
C        L'OBJET DEFINI PAR P1,P2,P3 SUR Q1,Q2,Q3
C     POSITIONEMENT DEFINIE PAR :
C     P1 EN Q1
C     P2 APPARTIENT A Q1,Q2
C       (VECTEUR P1,P2 COLINEAIRE AU VECTEUR Q1,Q2
C     P3 APPARTIENT AU PLAN Q1,Q2,Q3
C       (VECTEUR NORMAL A (P1,P2),(P1,P3) COLINAIRE A LA NORMALE
C       A (Q1,Q2),(Q1,Q3)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      REAL  V1(3),T1(3),V2(3),T2(3)
C
      INTEGER I,L
      REAL O1(3),OX1(3),OY1(3),OZ1(3),MATP1(4,4)
      REAL O2(3),OX2(3),OY2(3),OZ2(3),MATP2(4,4)
      REAL MATP1I(4,4)
      DO 1 L=1,3
        V1(L)=P2(L)-P1(L)
        T1(L)=P3(L)-P1(L)
        V2(L)=Q2(L)-Q1(L)
        T2(L)=Q3(L)-Q1(L)
1     CONTINUE
C     DEFINITION D'UN REPERE LOCAL A P1,V1,T1
C        O1  EN P1
C        OX1 SUR V1
C        OZ1 // V1 X T1
C        OY1 = OZ1 X OX1
      DO 2 I=1,3
C       O1 EN P1
        O1(I)=P1(I)
C       OX1 SUR V1
        OX1(I)=V1(I)
2     CONTINUE
C     OX1 SUR V1     ( UNITAIRE)
      CALL NRMVCT(OX1,OX1)
C     OZ1 // V1 X T1
      CALL PRDVCT(V1,T1,OZ1)
C     OZ1 // V1 X T1 ( UNITAIRE )
      CALL NRMVCT(OZ1,OZ1)
C     OY1=OZ1 X OX1  ( UNITAIRE )
      CALL PRDVCT(OZ1,OX1,OY1)
C     MATRICE PASSANT DU REPERE LOCAL AU REPERE GENERAL
      CALL MATUNI(MATP1)
      DO 3 I=1,3
        MATP1(I,1)=OX1(I)
        MATP1(I,2)=OY1(I)
        MATP1(I,3)=OZ1(I)
        MATP1(I,4)=O1(I)
3     CONTINUE
C     DEFINITION D'UN REPERE LOCAL A P2,V2,T2
C        O2  EN P2
C        OX2 SUR V2
C        OZ2 // V2 X T2
C        OY2 = OZ2 X OX2
      DO 4 I=1,3
C       O2 EN P2
        O2(I)=P2(I)
C       OX2 SUR V2
        OX2(I)=V2(I)
4     CONTINUE
C     OX2 SUR V2     ( UNITAIRE)
      CALL NRMVCT(OX2,OX2)
C     OZ2 // V2 X T2
      CALL PRDVCT(V2,T2,OZ2)
C     OZ2 // V2 X T2 ( UNITAIRE )
      CALL NRMVCT(OZ2,OZ2)
C     OY2=OZ2 X OX2  ( UNITAIRE )
      CALL PRDVCT(OZ2,OX2,OY2)
C     MATRICE PASSANT DU REPERE LOCAL AU REPERE GENERAL
      CALL MATUNI(MATP2)
      DO 5 I=1,3
        MATP2(I,1)=OX2(I)
        MATP2(I,2)=OY2(I)
        MATP2(I,3)=OZ2(I)
        MATP2(I,4)=O2(I)
5     CONTINUE
C                                                 -1
C     MATRICE PASSANT DE P1 A P2 MAT=MATP2 X MATP1
C                   -1
C     MATP1I = MATP1
      CALL INVMAT(MATP1,MATP1I)
C     MATP1I= MATP2 X MATP1I
      CALL PRDMAT(MATP2,MATP1I)
C     MAT = MATP1I X MAT
      CALL PRDMAT(MATP1I,MAT)
      END
