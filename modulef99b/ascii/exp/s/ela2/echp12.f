      SUBROUTINE ECHP12(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,NDSM,
     +SURFAC,LSURFA,X,Y,IE,RT,U1,B1,A1)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCULE LES MATRICES ELEMENTAIRES DE REMONTEE AUX DEPLACEMENTS
C  ---   DE L ELEMENT TRIA HP12
C      POUR LE PROBLEME ELASTIQUE,EN DIMENSION 2,EN FORMULATION HYBRIDE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES : VOIR BROCHURE 95
C  ----------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR:DESROCHE X,LAN189,PARIS,JUILLET 1981
C  ...................................................................
      DOUBLE PRECISION U1,A1,B1,C,AINV,A2,SE2,S,T11,T12,T21,T22,
     +T31,T32,SURFAC
      DIMENSION IE( *),RT(2,*),U1( *),B1(6, *),A1(NDSM,*),C(12,6)
     +,MM(6,6),SE2(9,2,4),AINV(21),A2(10,6),SURFAC(NDSM,2,*),X(*),Y(*)
      COMMON/THELA0/IV,IS,IL,IP,X21,Y21,X31,Y31,X32,Y32,
     +DELTA,D1,D2,D3,T11,T12,T21,T22,T31,T32,C,AINV,
     +SE2,SENS(3),NW(665)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST= 20 +93*NBREMO +6*NBREMO*NDSM
      NSTOC=-1
      GO TO (1,2),NOCAL
    1 LSURFA=8*NBREMO*NDSM
      NINDI=2
      RETURN
    2 CONTINUE
C
      IE(1)=2
      IE(2)=14
      IE(3)=20
      IE(4)=2
      IE(5)=2
      IE(6)=3
      IE(7)=NTYTA
      IE(8)=6
      IE(9)=12
      IE(10)=NDSM
      DO 3 I=11,14
    3 IE(I)=0
C
      DO 4 I=1,3
    4 RT(1,I)=X(I)
      DO 5 I=1,3
    5 RT(2,I)=Y(I)
C
C   DECLARATION DE U1 COMME IDENTITE
C
      DO 6 I=1,21
    6 U1(I)=0.D0
      DO 7 I=1,6
      II=I*(I+1)/2
    7 U1(II)=1.D0
C
C    CALCUL DE B1
C
      DO 8 I=1,6
      DO 9 J=1,12
    9 B1(I,J)=-C(J,I)
    8 CONTINUE
C
C    CALCUL DE A1 : A1=AINV*A2
C
      DO 10 II=1,NDSM
      DO 11 I=1,6
      S=0.
      DO 12 KK=1,2
      DO 13 J=1,4
      S=S+SURFAC(II,KK,J)*SE2(I,KK,J)
   13 CONTINUE
   12 CONTINUE
      A2(II,I)=S*DELTA
   11 CONTINUE
      DO 14 I=1,6
      DO 15 J=1,I
      MM(I,J)=I*(I-1)/2+J
      MM(J,I)=MM(I,J)
   15 CONTINUE
   14 CONTINUE
      DO 16 I=1,6
      S=0.
      DO 17 J=1,6
      III=MM(I,J)
   17 S=S+A2(II,J)*AINV(III)
   16 A1(II,I)=S
   10 CONTINUE
      END
