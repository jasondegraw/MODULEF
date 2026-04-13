      SUBROUTINE EXAMAS(NTYP,NPE,X,Y,Z,RO,IP,P,DP,DPQ1,ME)
C ......................................................................
C   *******************************************************************
C
C     CALCUL DE LA MATRICE EMENTAIRE DE MASSE
C     LA MATRICE ETANT SYMETRIQUE,
C       ON NE CALCULE QUE LA PARTIE SUPERIEURE
C     LES BLOCS SUPERIEURS NON DIAGONAUX SONT NULS
C     ON CALCULE D ABORD LE DETERMINANT DE LA MATRICE JACOBIENNE DE F
C   *******************************************************************
      REAL X(NPE),Y(NPE),Z(NPE)
      DOUBLE PRECISION            RO,
     +P(27, *),DP(27,3, *),DPQ1(8,3,*),ME(   *),
     +DEL(7,7,7),DEL1(7,7,7),Q51(5,5,5),Q71(7,7,7),EPS,KF1,KF2,T,
     +DF(27,3,3)
      INTEGER IP( *)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
 1000 FORMAT ( 'LE DETERMINANT DE LA MATRICE DERIVEE EST NUL')
      DO  10 I=1,3
      DO 10 J=1,3
      DO 10 K=1,3
      DO 10 L=1,3
      DO 10 M=1,3
   10     DF(9*(M-1)+3*(L-1)+K,I,J)=0D0
      IF(NTYP)1,1,2
    1 DO 11 I=1,3
      DO 11 K=1,2
      DO 11 L=1,2
      DO 11 M=1,2
        DO 11 N=1,NPE
          DF(9*(M-1)+3*(L-1)+K,I,1)=DF(9*(M-1)+3*(L-1)+K,I,1)
     +                             +DPQ1(4*(M-1)+2*(L-1)+K,I,N)*X(N)
          DF(9*(M-1)+3*(L-1)+K,I,2)=DF(9*(M-1)+3*(L-1)+K,I,2)
     +                             +DPQ1(4*(M-1)+2*(L-1)+K,I,N)*Y(N)
   11     DF(9*(M-1)+3*(L-1)+K,I,3)=DF(9*(M-1)+3*(L-1)+K,I,3)
     +                             +DPQ1(4*(M-1)+2*(L-1)+K,I,N)*Z(N)
      GO TO 3
    2 DO 12 I=1,3
      DO 12 K=1,3
      DO 12 L=1,3
      DO 12 M=1,3
        DO 12 N=1,NPE
          DF(9*(M-1)+3*(L-1)+K,I,1)=DF(9*(M-1)+3*(L-1)+K,I,1)+
     +                  DP(9*(M-1)+3*(L-1)+K,I,N)* X(N)
          DF(9*(M-1)+3*(L-1)+K,I,2)=DF(9*(M-1)+3*(L-1)+K,I,2)+
     +                  DP(9*(M-1)+3*(L-1)+K,I,N)* Y(N)
   12     DF(9*(M-1)+3*(L-1)+K,I,3)=DF(9*(M-1)+3*(L-1)+K,I,3)+
     +                  DP(9*(M-1)+3*(L-1)+K,I,N)* Z(N)
    3 DO 70 I=1,60
        DO 70 J=I,60
   70     ME(J*(J-1)/2+I)=0D0
      DO 71 I=1,7
        DO 71 J=1,7
          DO 71 K=1,7
   71       DEL(I,J,K)=0.D+00
          J1=1
      J2=2
          J3=3
          I1=1
          I2=2
          I3=3
   76 CALL MUPOLD (DF(1,I1,J1),3,DF(1,I2,J2),3,Q51,5)
      CALL MUPOLD(Q51,5,DF(1,I3,J3),3,Q71,7)
      CALL SOMD(DEL ,Q71,DEL,7)
      IF(J1-2) 73,74,75
   73     J1=2
          J2=3
          J3=1
          GOTO 76
   74     J1=3
          J2=1
          J3=2
          GO TO 76
   75 DO 61 I=1,7
        DO 61 J=1,7
          DO 61 K=1,7
   61       DEL1(I,J,K)=0.D+00
          J3=3
          J2=2
          J1=1
          I3=1
          I2=2
          I1=3
   66 CALL MUPOLD (DF(1,I1,J1),3,DF(1,I2,J2),3,Q51,5)
      CALL MUPOLD(Q51,5,DF(1,I3,J3),3,Q71,7)
      CALL SOMD(DEL1,Q71,DEL1,7)
      IF(I3-2) 63,64,65
   63     I3=2
          I2=3
          I1=1
          GO TO 66
   64     I3=3
          I2=1
          I1=2
          GO TO 66
   65 DO 67 I=1,7
        DO 67 J=1,7
          DO 67 K=1,7
   67        DEL(I,J,K)=DEL(I,J,K)-DEL1(I,J,K)
      IF(DEL(1,1,1)) 68,69,80
   69 WRITE (IMPRIM,1000)
      STOP
   68 EPS=-1.D+00
      GO TO 81
   80 EPS=1.D+00
      GO TO 81
C   *******************************************************************
C     DEL(1,1,1) EST LA VALEUR DU DETERMINANT DE DF AU POINT 0,0,0
C     ON CALCULE EXACTEMENT L'INTEGRALE SUR LE CUBE DE REFERENCE
C     DE P(I)*P(J)*DEL .SEULS LES TERMES DE DEGRE PAIR EN CHACUNE
C     DES VARIABLES ONT UNE INTEGRALE NON NULLE
C     L ANALYSE DE LA MATRICE JACOBIENNE MONTRE QUE
C     LES TERMES DE DEL DE DEGRE 7  EN UN INDICE AU MOINS
C     SONT NULS .LEUR CONTRIBUTION A L INTEGRALEEST NULLE
C     ON NE FERA QUE LE PRODUIT  DE TERMES  DE DEL DE DEGRE
C     INFERIEURS OU EGAUX A6 AVEC LES TERMES DE PI*PJ
C     SUCEPTIBLES D AVOIR UNE CONTRIBUTION NON NULLE A L INTRGRALE
C     C.A.D. TELS QUE  LA SOMME DES DEGRE  EN CHACUN DES INDICES SOIT  P
C   *******************************************************************
   81 EPS=EPS*RO*8.D+00
      DO 82 I2=1,20
        DO 82 J2=I2,20
      T=0.D+00
      CALL MUPOLD(P(1,I2),3,P(1,J2),3,Q51,5)
C         Q51 EST LE PRODUIT PI2*PJ2
          DO 84 K1=1,5,2
            DO 84 L1=1,6,2
              KF1=K1+L1-1.D+00
              DO 85 K2=1,5,2
                DO 85 L2=1,6,2
                  KF2=K2+L2-1.D+00
                  DO 86 K3=1,5,2
                    DO 86 L3=1,6,2
   86                  T=T+Q51(K1,K2,K3)*DEL(L1,L2,L3)/(KF1*KF2*(K3+L3-
     +              1.D+00))
                  DO 87 K3=2,5,2
                    DO 87 L3=2,6,2
   87                 T=T+Q51(K1,K2,K3)*DEL(L1,L2,L3)/(KF1*KF2*(K3+L3-
     +              1.D+00))
   85           CONTINUE
              DO 88 K2=2,5,2
                DO 88 L2=2,6,2
                  KF2=K2+L2-1.D+00
                  DO 89 K3=1,5,2
                    DO 89 L3=1,6,2
   89                 T=T+Q51(K1,K2,K3)*DEL(L1,L2,L3)/(KF1*KF2*(K3+L3-
     +              1.D+00))
                  DO 90 K3=2,5,2
                    DO 90 L3=2,6,2
   90                 T=T+Q51(K1,K2,K3)*DEL(L1,L2,L3)/(KF1*KF2*(K3+L3-
     +              1.D+00))
   88           CONTINUE
   84       CONTINUE
          DO 91 K1=2,5,2
            DO 91 L1=2,6,2
              KF1=K1+L1-1.D+00
              DO 92 K2=1,5,2
                DO 92 L2=1,6,2
                  KF2=K2+L2-1.D+00
                  DO 93 K3=1,5,2
                    DO 93 L3=1,6,2
   93                 T=T+Q51(K1,K2,K3)*DEL(L1,L2,L3)/(KF1*KF2*(K3+L3-
     +              1.D+00))
                  DO 94 K3=2,5,2
                    DO 94 L3=2,6,2
   94                 T=T+Q51(K1,K2,K3)*DEL(L1,L2,L3)/(KF1*KF2*(K3+L3-
     +              1.D+00))
   92               CONTINUE
                  DO 95 K2=2,5,2
                    DO 95 L2=2,6,2
                      KF2=K2+L2-1.D+00
                      DO 96 K3=1,5,2
                        DO 96 L3=1,6,2
   96                 T=T+Q51(K1,K2,K3)*DEL(L1,L2,L3)/(KF1*KF2*(K3+L3-
     +              1.D+00))
                      DO 97 K3=2,5,2
                        DO 97 L3=2,6,2
   97                 T=T+Q51(K1,K2,K3)*DEL(L1,L2,L3)/(KF1*KF2*(K3+L3-
     +              1.D+00))
   95               CONTINUE
   91       CONTINUE
        T=T*EPS
C     LA RESTRICTION DE IP A CHACUN DES TROIS INTERVALLES (1,20),(21,40)
C     ETANT CROISSANTE,
          I3=IP(I2)
          J3=IP(J2)
          I4=IP(I2+20)
          J4=IP(J2+20)
          I5=IP(I2+40)
          J5=IP(J2+40)
          ME(J3*(J3-1)/2+I3)=T
          ME(J4*(J4-1)/2+I4)=T
          ME(J5*(J5-1)/2+I5)=T
   82   CONTINUE
      END
