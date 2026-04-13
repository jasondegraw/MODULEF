      SUBROUTINE ESCLTR(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,SURFAF,
     +                  LSURFF,ARET,LARET,NOREF,NDSM,BE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES SECONDS MEMBRES ELEMENTAIRES POUR L'ELEMENT DE
C        PLAQUE TRIACLTR (ELEMENT DE CLOUGH-TOCHER REDUIT)
C  PARAMETRES D'ENTREE
C        NOCAL - NO D'APPEL DU SP - NOCAL = 1 INITIALISATION
C                DES CARACTERISTIQUES DES SECONDS MEMBRES
C                (NMMAST,NTYTA,NINDI,NSTOC) ET DU PARAMETRE LSURFF
C                NOCAL = 2  CALCUL DES SECONDS MEMBRES
C        NMMAST - NBRE DE MOTS DU TABLEAU DES SECONDS MEMBRES
C        NTYTA - TYPE DU TABLEAU (5 - DOUBLE PRECISION)
C        NINDI - NBRE D' INDICES DU TABLEAU
C        NSTOC - CODE DE STOCKAGE (-1 NON SYMETRIQUE)
C        X,Y   -  COORDONNEES DES POINTS DE L' ELEMENT
C        SURFAF - VALEURS DE LA PRESSION AUX SOMMETS DE L'ELEMENT
C        LSURFF - NBRE DE MOTS DU TABLEAU SURFAF
C        NDSM - NBRE DES CAS DE CHARGE
C  PARAMETER RESULTAT
C        BE - BE(NDSM,9) LES NDSM SECONDS MEMBRES ELEMENTAIRES
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C        PROGRAMMEUR - ** C. CHINOSI ** - ISTITUTO DI MATEMATICA -
C                                        PAVIA - OCTOBRE 1982
C ....................................................................
      DOUBLE PRECISION BE,SURFAF,A11,A12,A21,A22,DETER,ARET(NDSM,12),
     +                 A13,A23,PDF,PDM,DSQRT,P(9),PX(9),PY(9),XL,YL,
     +                 XLL,YLL,ARELON,XNU,YNU,XJI,YJI,GAUSS(2)
      DIMENSION BE(NDSM,*),X(*),Y(*),SURFAF(*),NOREF(*)
      COMMON/THELA0/I1,I2,I3,I4,A11,A12,A21,A22,DETER,SOL(30,9),A13,
     +              A23,N(736)
      DATA GAUSS/ -.577350269189626 D0 , .577350269189626 D0 /
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST=9*NBREMO*NDSM
      NSTOC=-1
      IF(NOCAL-1)1,1,2
    1 NINDI=2
      LSURFF=3*NBREMO*NDSM
      LARET=4*NBREMO*NDSM
      RETURN
    2 IF(I2)3,3,4
    3 A11=DBLE(X(2))-DBLE(X(1))
      A12=DBLE(X(3))-DBLE(X(1))
      A21=DBLE(Y(2))-DBLE(Y(1))
      A22=DBLE(Y(3))-DBLE(Y(1))
      DETER=A11*A22-A12*A21
      CALL AZEROD(NDSM,9,1,BE)
      CALL FBASE(X,Y)
      I2=1
    4 CALL TNCLTR(NDSM,BE,SURFAF,X,Y)
      DO 5 K=1,NDSM
      DO 5 I=1,9
    5 BE(K,I)=DETER*BE(K,I)/6.D0
C
C   CONTRIBUTIONS DES ARETES
C
      DO 12 I=1,3
      IF( NOREF(I) ) 8,12,8
    8   A13=DBLE(X(3))-DBLE(X(2))
        A23=DBLE(Y(3))-DBLE(Y(2))
        J = MOD(I,3) + 1
        XJI = X(J) - X(I)
        YJI = Y(J) - Y(I)
        ARELON = DSQRT(XJI**2 + YJI**2)
        XNU = YJI/ARELON
        YNU = -XJI/ARELON
        DO 11 L=1,2
          XL = .5D0*XJI*GAUSS(L) + .5D0*( DBLE(X(I)) + DBLE(X(J)) )
          YL = .5D0*YJI*GAUSS(L) + .5D0*( DBLE(Y(I)) + DBLE(Y(J)) )
          XLL = XL*XL
          YLL = YL*YL
            DO 10 K = 1,NDSM
            PDF = .5D0*ARELON * ARET( K , 2*L-1 +4*(I-1) )
            PDM = .5D0*ARELON * ARET( K , 2*L +4*(I-1) )
            IF(PDF .EQ. 0.D0 .AND. PDM .EQ. 0.D0) GO TO 10
            K1 = 0
              DO 9 JJ = 1,9
                IF( I .EQ. 1 ) K1 = 20
                IF( I .EQ. 3 ) K1 = 10
                P(JJ) = SOL(K1+1,JJ)+SOL(K1+2,JJ)*XL+SOL(K1+3,JJ)*YL+
     +                  SOL(K1+4,JJ)*XLL+SOL(K1+5,JJ)*XL*YL+
     +                  SOL(K1+6,JJ)*YLL+SOL(K1+7,JJ)*XLL*XL+
     +                  SOL(K1+8,JJ)*YLL*YL+SOL(K1+9,JJ)*XLL*YL+
     +                  SOL(K1+10,JJ)*XL*YLL
                PX(JJ) =SOL(K1+2,JJ)+2*SOL(K1+4,JJ)*XL+SOL(K1+5,JJ)*YL+
     +                  3*SOL(K1+7,JJ)*XLL+2*SOL(K1+9,JJ)*XL*YL+
     +                  SOL(K1+10,JJ)*YLL
                PY(JJ) =SOL(K1+3,JJ)+SOL(K1+5,JJ)*XL+2*SOL(K1+6,JJ)*YL+
     +                  3*SOL(K1+8,JJ)*YLL+SOL(K1+9,JJ)*XLL+
     +                  2*SOL(K1+10,JJ)*XL*YL
    9         CONTINUE
              DO 7 JJ=1,9
                BE(K,JJ) = BE(K,JJ) + PDF * P(JJ) +
     +                     PDM * ( PX(JJ) * XNU + PY(JJ) * YNU )
    7         CONTINUE
   10       CONTINUE
   11     CONTINUE
   12   CONTINUE
C
      END
