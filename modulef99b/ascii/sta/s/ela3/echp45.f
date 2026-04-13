      SUBROUTINE ECHP45(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,NDSM,
     +VOLUME,LVOLUM,X,Y,Z,IE,RT,U1,B1,A1)
C *****************************************************************
C                       SP ECHP45
C *****************************************************************
C BUT:
C *****
C CALCULE LES MATRICES ELEMENTAIRES DE REMONTEE AUX DEPLACEMENTS
C DE L ELEMENT TETR HP45
C POUR LE PROBLEME ELASTIQUE,EN DIMENSION 3,EN FORMULATION HYBRIDE
C *****************************************************************
C PARAMETRES D ENTREE:
C **********************
C NOCAL: OPTION DE CALCUL
C NMMAST:LONGUEUR TOTALE DES TABLEAUX
C NTYTA:TYPE=5 (REEL DOUBLE PRECISION)
C NINDI:NOMBRE D INDICES=2
C NSTOC=TYPE DE STOCKAGE=-1 ( NON SYMETRIQUE)
C VOLUME=SECONDS MEMBRES AUX PTS D'INTEGRATION NUMERIQUE
C LVOLUM=NOMBRE DE MOTS DU TABLEAU VOLUME
C NDSM=NOMBRE DE SECONDS MEMBRES
C X:ABSCISSE DES POINTS DE L ELEMENT
C Y:ORDONNEE DES POINTS DE L ELEMENT
C Z COTES DES POINTS DE L'ELEMENT
C *****************************************************************
C PARAMETRES DE SORTIES:
C ***********************
C IE:TABLEAU DESCRIPTIF DES MATRICES ET VECTEURS
C RT::TABLEAU DES COORDONNEES DES NOEUDS OU SONT CALCULES LES
C DEPLACEMENTS
C U1:MATRICE TRIANGULAIRE SUPERIEURE(CAS LIMITE,DECLAREE POUR
C COMPATIBILITE
C B1:MATRICE COMPLETE
C A1 :VECTEURS
C *****************************************************************
C PROGRAMMEUR:DESROCHES X,LAN189,PARIS,OCTOBRE 1981
C *****************************************************************
C ......................................................................
      DOUBLE PRECISION U1(*),A1,B1,C,AINV,A2,S,VOLUME,VAL
      DIMENSION IE( *),RT(3, *),B1(30, *),A1(NDSM, *),C(45,30)
     +,MM(30,30),AINV(465),A2(5,30),VOLUME(NDSM,3,*)
      DIMENSION X(*),Y(*),Z(*),VAL(10,8)
      COMMON/THELA0/IV,IS,IL,IP,AW(27),DELTA,BW(18),VAL,NW(814)
      COMMON/CMHP45/C,AINV
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST= 44 + 1350*NBREMO + 30*NBREMO*NDSM
      NSTOC=-1
      GO TO (1,2),NOCAL
    1 LVOLUM=24*NBREMO*NDSM
      NINDI=2
      RETURN
    2 CONTINUE
C
      IE(1)=2
      IE(2)=14
      IE(3)=44
      IE(4)=2
      IE(5)=3
      IE(6)=10
      IE(7)=NTYTA
      IE(8)=30
      IE(9)=45
      IE(10)=NDSM
C
      DO 3 I=11,14
    3 IE(I)=0
C
      DO 6 I=1,4
      RT(1,I)=X(I)
      RT(2,I)=Y(I)
      RT(3,I)=Z(I)
    6 CONTINUE
      RT(1,5)=(X(1)+X(2))/2.
      RT(2,5)=(Y(1)+Y(2))/2.
      RT(3,5)=(Z(1)+Z(2))/2.
      RT(1,6)=(X(2)+X(3))/2.
      RT(2,6)=(Y(2)+Y(3))/2.
      RT(3,6)=(Z(2)+Z(3))/2.
      RT(1,7)=(X(1)+X(3))/2.
      RT(2,7)=(Y(1)+Y(3))/2.
      RT(3,7)=(Z(1)+Z(3))/2.
      RT(1,8)=(X(3)+X(4))/2.
      RT(2,8)=(Y(3)+Y(4))/2.
      RT(3,8)=(Z(3)+Z(4))/2.
      RT(1,9)=(X(1)+X(4))/2.
      RT(2,9)=(Y(1)+Y(4))/2.
      RT(3,9)=(Z(1)+Z(4))/2.
      RT(1,10)=(X(2)+X(4))/2.
      RT(2,10)=(Y(2)+Y(4))/2.
      RT(3,10)=(Z(2)+Z(4))/2.
C
C    CALCUL DE B1
C
      DO 8 I=1,30
      DO 9 J=1,45
    9 B1(I,J)=-C(J,I)
    8 CONTINUE
C
C    CALCUL DE A1 : A1=AINV*A2
C
      DO 10 II=1,NDSM
      DO 11 I=1,10
      DO 12 J=1,3
      KK=3*(I-1)+J
      S=0.D0
      DO 13 K=1,8
      S=S+VOLUME(II,J,K)*VAL(I,K)
   13 CONTINUE
      A2(II,KK)=S*DELTA
   12 CONTINUE
   11 CONTINUE
      DO 14 I=1,30
      DO 15 J=1,I
      MM(I,J)=I*(I-1)/2+J
      MM(J,I)=MM(I,J)
   15 CONTINUE
   14 CONTINUE
      DO 16 I=1,30
      S=0.
      DO 17 J=1,30
      III=MM(I,J)
   17 S=S+A2(II,J)*AINV(III)
   16 A1(II,I)=S
   10 CONTINUE
      END
