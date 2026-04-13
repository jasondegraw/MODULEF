      SUBROUTINE CONTRA (NBDLN,NBNE,X,Y,Z,COTE,E,E3,NBP,NBPN,NBI,
     &                       DTAUN,D2TAUN,DTAU,D2TAU,PHI,
     &                       DPHI,P0,D1P0,D2P0,PREF,
     &                       D1PREF,D2PREF,DPHIX,D1PX,D2PX,SIGMA,CSIGMA)
C***********************************************************************
C     UNIVERSITE DE BRETAGNE OCCIDENTALE   ---   I.U.T. DE LORIENT     *
C***********************************************************************
C     LABORATOIRE DE PRODUCTIQUE        CENTRE DE GENIE INDUSTRIEL     *
C          TEL 97.05.94.11              56520        GUIDEL-PLAGES     *
C***********************************************************************
C***********************************************************************
C                                                                      *
C     DATE:        16/01/92                                            *
C                                                                $     *
C     AUTEUR:      B.TATHI/G.RIO                                       *
C                                                                $     *
C     PROJET:      ELEMENT FINI PLAQUE EPAISSE - MODULEF               *
C                                                                $     *
C***********************************************************************
C***********************************************************************
C                                                                      *
C                                                                      *
C     BUT:        CALCULE LA REMONTEE DES CONTRAINTES AUX POINTS       *
C                 D'INTEGRATION                                        *
C                                                                $     *
C '''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''' *
C     VARIABLES:                                                       *
C                  ..................................... EN ENTREE     *
C                                                                      *
      INTEGER     NBNE,NBP,NBI,NBDLN,NBPN(NBNE)
      DOUBLE PRECISION      PHI(NBNE,NBI),DPHI(2,NBNE,NBI),
     &            DTAUN(2,NBNE,NBNE), D2TAUN(2,2,NBNE,NBNE),
     &            DTAU(2,NBNE,NBI), D2TAU(2,2,NBNE,NBI),
     &            P0(NBNE,NBP,NBI), D1P0(2,NBNE,NBP,NBI),
     &            D2P0(2,2,NBNE,NBP,NBI)
      DOUBLE PRECISION      COTE(2),E(2,2,2,2),E3(2,2)
      REAL        X(*),Y(*),Z(*)
C                  ..................................... EN SORTIE     *
      DOUBLE PRECISION       PREF(NBNE,NBP,NBI),D1PREF(2,NBNE,NBP,NBI),
     &             D2PREF(2,2,NBNE,NBP,NBI)
      DOUBLE PRECISION       DPHIX(2,NBNE),D1PX(2,NBNE,NBP),
     &             D2PX(2,2,NBNE,NBP)
      DOUBLE PRECISION       SIGMA(6,NBDLN*NBNE,NBI)
      REAL         CSIGMA(3,NBI)
C                                                                $     *
C                  ...................................... INTERNES     *
C                                                                      *
      DOUBLE PRECISION       DET,J1(4),T1(8),T2(16)
      DOUBLE PRECISION       F,T,H,M
      INTEGER      IP0,NDDL,ND,NG0
      INTEGER      I,J,IA,IB,IC,ID,NI,N,IP
      DOUBLE PRECISION       HAUT
      DOUBLE PRECISION       ZI
      DOUBLE PRECISION       EPS(3,3),SIG(3,3),SG(32),DPSI(2,2)
      DOUBLE PRECISION       DU(3,3),DU0(3,2),D2U3(2,2),PSI(2)
C                                                                      *
C***********************************************************************
C***********************************************************************
C                                                                      *
C     CORPS DU PROGRAMME:                                              *
C                                                                      *
C                                                                      *
      IG0= 2+NBP
      IP0= 2
      NDDL= NBDLN*NBNE
      HAUT=COTE(2)-COTE(1)
      ZI=(HAUT/2)+COTE(1)

      CALL DINVEC(SIGMA,6*NDDL*4)
      CALL DINVEC(CSIGMA,12)

C      -----------------
C      CALCUL DE F,H,T,M
C      -----------------
       F=-(4.D0*ZI**3)/(3*HAUT**2)
       H=ZI+F
       T=-(4.D0*ZI**2)/(HAUT**2)
       M=1.D0-T

C -----------------------------------------------------
C          CALCUL DES COORDONNEES DES POINTS
C -----------------------------------------------------
      DO 10 NI=1,NBI
        DO 20 N=1,NBNE
          CSIGMA(1,NI)=CSIGMA(1,NI)+PHI(N,NI)*X(N)
          CSIGMA(2,NI)=CSIGMA(2,NI)+PHI(N,NI)*Y(N)
20      CONTINUE
        CSIGMA(3,NI)=ZI
10    CONTINUE

C     --------------------------------------------------------------
C     CALCUL DES FONCTIONS D'INTERPOLATION P SUR L'ELEMENT REFERENCE
C     --------------------------------------------------------------
      CALL P0PREF (X,Y,Z,NBNE,DTAUN,D2TAUN,
     &                 NBP,NBPN,NBI,P0,D1P0,D2P0,
     &                 PREF,D1PREF,D2PREF)

      DO 30 NI=1,NBI
C         --------------------------
C         CALCUL DES DERIVEES EN X,Y
C         --------------------------
          CALL TRANSE (X,Y,Z,NBNE,DTAU(1,1,NI),D2TAU(1,1,1,NI),
     &                    DET,J1,T1,T2)
          CALL DDX(J1,T1,T2,NBNE,NBP,NBPN,
     &             DPHI(1,1,NI),D1PREF(1,1,1,NI),D2PREF(1,1,1,1,NI),
     &             DPHIX,D1PX,D2PX)

C         ------------------------------
C         BOUCLE SUR LES DDL DE L'ELEMENT
C         ------------------------------
          DO 40 ND= 1,NDDL
              CALL DINVEC(SG,NDDL)
              SG(ND)= 1.D0

C             -----------------------------------------
C             CALCUL DES DERIVEES SUR LA SURFACE NEUTRE
C             -----------------------------------------
              CALL DINVEC(PSI,2)
              CALL DINVEC(DU0,6)
              CALL DINVEC(DPSI,4)
              CALL DINVEC(D2U3,4)
              DO 110 N= 1,NBNE
                  NG0= NBDLN*(N-1)
                  DO 120 IB= 1,2
                      PSI(IB)= PSI(IB) + PHI(N,NI)*SG(IB+IG0+NG0)
                      DO 130 IA= 1,2
                       DU0(IA,IB)= DU0(IA,IB) + DPHIX(IB,N)*SG(IA+NG0)
                          DPSI(IA,IB)= DPSI(IA,IB)
     &                             + DPHIX(IB,N)*SG(IA+IG0+NG0)
130                   CONTINUE
                      DO 140 IP= 1,NBPN(N)
                       DU0(3,IB)= DU0(3,IB)
     &                           + D1PX(IB,N,IP)*SG(IP+IP0+NG0)
                          DO 150 IC= 1,2
                              D2U3(IB,IC)= D2U3(IB,IC)
     &                            + D2PX(IB,IC,N,IP)*SG(IP+IP0+NG0)
150                       CONTINUE
140                   CONTINUE
120               CONTINUE
110           CONTINUE

C             ------------------------
C             CALCULS DANS L'EPAISSEUR
C             ------------------------
C             -----------------------------
C             CALCUL DES DERIVEES EN X ET Y
C             -----------------------------
              DO 160 IB= 1,2
                  DO 170 IA= 1,2
                      DU(IA,IB)= DU0(IA,IB)
     &                          + D2U3(IA,IB)*F + DPSI(IA,IB)*H
170               CONTINUE
                  DU(3,IB)= DU0(3,IB)
160           CONTINUE

C             ------------------------
C             CALCUL DES DERIVEES EN Z
C             ------------------------
              DO 190 IA= 1,2
                     DU(IA,3)= DU0(3,IA)*T+ PSI(IA)*M
190           CONTINUE
              DU(3,3)= 0.D0

C             -----------------------
C             CALCUL DES DEFORMATIONS
C             -----------------------
              DO 210 I= 1,3
                  DO 220 J= 1,3
                    EPS(I,J)= 0.5D0*(DU(I,J)+DU(J,I))
220               CONTINUE
210           CONTINUE

C             ----------------------
C             CALCUL DES CONTRAINTES
C             ----------------------
              CALL DINVEC(SIG,9)
              DO 70 IA=1,2
                 DO 80 IB=1,2
                   DO 90 IC=1,2
                     DO 100 ID=1,2
                       SIG(IA,IB)=SIG(IA,IB)+E(IA,IB,IC,ID)*EPS(IC,ID)
100                  CONTINUE
90                 CONTINUE
80               CONTINUE
70            CONTINUE
              SIG(1,3)=SIG(1,3)+2.D0*E3(1,1)*EPS(1,3)
              SIG(2,3)=SIG(2,3)+2.D0*E3(2,2)*EPS(2,3)

              SIGMA(1,ND,NI)=SIG(1,1)
              SIGMA(2,ND,NI)=SIG(2,2)
              SIGMA(3,ND,NI)=SIG(1,2)
              SIGMA(6,ND,NI)=SIG(1,3)
              SIGMA(5,ND,NI)=SIG(2,3)
              SIGMA(4,ND,NI)=0.D0
40       CONTINUE
30    CONTINUE

      RETURN
      END
