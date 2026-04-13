      SUBROUTINE RAIDLO (X,Y,Z,NBNE,NBC,NBP,NBPN,NBI,PI,
     &                    E1,EF,EH,EFF,EFH,EHH,E3TT,E3MT,E3MM,
     &                    DTAUN,D2TAUN,DTAU,D2TAU,
     &                    PHI,DPHI,P0,D1P0,D2P0,
     &                    PREF,D1PREF,D2PREF,
     &                    DPHIX,D1PX,D2PX,
     &                    PP,DD,PD1,DD2,D1D1,D2D2,
     &                    RL,AE)
C                                                                $     *
C***********************************************************************
C     UNIVERSITE DE BRETAGNE OCCIDENTALE   ---   I.U.T. DE LORIENT     *
C***********************************************************************
C  LABORATOIRE DE GENIE MECANIQUE ET PRODUCTIQUE      TEL 97.05.94.11  *
C          CENTRE DE GENIE INDUSTRIEL  56520 GUIDEL-PLAGES             *
C***********************************************************************
C***********************************************************************
C                                                                      *
C     DATE:        24/12/91                                            *
C                                                                $     *
C     AUTEUR:      B.TATHI                                             *
C                                                                $     *
C     BUT:         CALCUL DE LA RAIDEUR LOCALE                         *
C                                                                $     *
C***********************************************************************
C***********************************************************************
C                                                                      *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     VARIABLES D'ENTREE:                                              *
C     ------------------                                               *
C     X,Y,Z: COORDONNEES DES NOEUDS                                    *
C     NBNE: NOMBRE DE NOEUDS DE L'ELEMENT                              *
C     NBC: NOMBRE DE COUCHES                                           *
C     NBP: NOMBRE MAXIMUM DE DDL POUR U3 PAR NOEUD                     *
C     NBPN: NOMBRE DE FONCTIONS PAR NOEUD                              *
C     NBI: NOMBRE DE POINTS D'INTEGRATION                              *
C     PI: POIDS D'INTEGRATION                                          *
C     E1,EF,EH,EFF,EFH,EHH,E3TT,E3MT,E3MM: PRODUITS DES TENSEURS       *
C              E,F,H,M,T INTEGRES SU L'EPAISSEUR                       *
C     DTAUN,D2TAUN: DERIVEES 1ERES ET 2NDES DE TAU AUX NOEUDS          *
C     DTAU,D2TAU: DERIVEES 1ERES ET 2NDES DE TAU AUX POINTS            *
C                 D'INTEGRATION                                        *
C     PHI,DPHI:FONCTION PHI ET SA DERIVEE                              *
C     P0,D1P0,D2P0: VALEURS DES FONCTIONS D'INTERPOLATION P ET         *
C                   DE LEURS DERIVEES 1ERES ET 2NDES AUX POINTS        *
C                   D'INTEGRATION                                      *
C                                                                      *
C     VARIABLES DE SORTIE:                                             *
C     -------------------                                              *
C     PREF,D1PREF,D2PREF: VALEURS DES FONCTIONS D'INTERPOLATION        *
C         P ET DE LEURS DERIVEES 1ERES ET 2NDES AUX POINTS             *
C         D'INTEGRATION PAR RAPPORT AUX VARIABLES NODALES REELLES      *
C     DPHIX,D1PX,D2PX: DERIVEES DES FONCTIONS EN X ET Y                *
C     PP,DD,PD1,DD2,D1D1,D2D2: PRODUITS DES FONCTIONS D'INTER-         *
C                              POLATION INTEGRES SUR LA SURFACE        *
C     RL: RAIDEUR LOCALE                                               *
C                                                                      *
C                                                                $     *
C     ''''''''''''''''DECLARATION DES VARIABLES'''''''''''''''''''     *
C     VARIABLES:                                                       *
C                                                                      *
C                  ..................................... EN ENTREE     *
C                                                                      *
      REAL        X(*),Y(*),Z(*)
      INTEGER     NBNE,NBC,NBP,NBI
      INTEGER     NBPN(NBNE)
      DOUBLE PRECISION E1(2,2,2,2),EF(2,2,2,2),EH(2,2,2,2,NBC),
     &          EFF(2,2,2,2),EFH(2,2,2,2,NBC),EHH(2,2,2,NBC,2,NBC),
     &          E3TT(2,2),E3MT(2,NBC,2),E3MM(2,NBC,2,NBC),
     &          PP(NBNE,NBNE),DD(2,NBNE,2,NBNE),PD1(NBNE,2,NBNE,NBP),
     &          DD2(2,NBNE,2,2,NBNE,NBP),D1D1(2,NBNE,NBP,2,NBNE,NBP),
     &          D2D2(2,2,NBP,2,2,NBP,NBNE*NBNE)
      DOUBLE PRECISION DTAUN(2,NBNE,NBNE),D2TAUN(2,2,NBNE,NBNE),
     &          DTAU(2,NBNE,NBI),D2TAU(2,2,NBNE,NBI),
     &          PHI(NBNE,NBI),DPHI(2,NBNE,NBI),P0(NBNE,NBP,NBI),
     &          D1P0(2,NBNE,NBP,NBI),D2P0(2,2,NBNE,NBP,NBI),PI(NBI)
C                                                                      *
C                  ..................................... EN SORTIE     *
C                                                                      *
      DOUBLE PRECISION PREF(NBNE,NBP,NBI),D1PREF(2,NBNE,NBP,NBI),
     &            D2PREF(2,2,NBNE,NBP,NBI),
     &            DPHIX(2,NBNE),D1PX(2,NBNE,NBP),D2PX(2,2,NBNE,NBP),
     &            RL(2+2*NBC+NBP,NBNE,2+2*NBC+NBP,NBNE),AE(*)
C                                                                $     *
C                  ...................................... INTERNES     *
C                                                                      *
      INTEGER     NDIM
      INTEGER     IA,IB,IR,IO,IG,IL,
     &            IP,IQ,N,M,NM,MC,LC,
     &            IPQ0,IG0,IL0,IIL,
     &            II1,JJ1,II2,JJ2,K,IPQ,IG00
C                                                                &     *
C***********************************************************************

C***********************************************************************
C                                                                      *
C     CORPS DU PROGRAMME:                                              *
C                                                                      *
C----------------------------------------------------------------------*

      NDIM= ((2+2*NBC+NBP)*NBNE)**2
      CALL DINVEC(RL,NDIM)

C     --------------------------------------
C     CALCUL DES FONCTIONS D'INTERPOLATION P
C     SUR L'ELEMENT DE REFERENCE
C     --------------------------------------
      CALL P0PREF (X,Y,Z,NBNE,DTAUN,D2TAUN,
     &                 NBP,NBPN,NBI,P0,D1P0,D2P0,
     &                 PREF,D1PREF,D2PREF)

C     -------------------------------------------------
C     CALCUL DES PRODUITS DES FONCTIONS D'INTERPOLATION
C     INTEGRES SUR LA SURFACE
C     -------------------------------------------------
      CALL INTFI (X,Y,Z,NBNE,NBP,NBPN,NBI,PI,
     &                DTAU,D2TAU,PHI,DPHI,PREF,D1PREF,D2PREF,
     &                DPHIX,D1PX,D2PX,PP,DD,PD1,DD2,D1D1,D2D2)

C     ---------------------------
C     CALCUL DE LA RAIDEUR LOCALE
C     ---------------------------
      IPQ0= 2*NBC
      IG00=2+NBP

C'''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
      DO 10 N=1,NBNE  
      DO 20 M=1,NBNE
      NM= N+NBNE*(M-1) 
C'''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''

C     -------------------------
C     SOMMATION DES TERMES EN E
C     -------------------------
C     '''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
C     --BOUCLES EN OMEGA ET BETA --
      DO 30 IO=1,2  
      DO 40 IB=1,2
C     '''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
  
      DO 50 IA=1,2
C         ------------------------------------
C         1)  V0(IA,M)* = 1, TERME EM U0(IR,N)
C         ------------------------------------
          DO 60 IR=1,2
              RL(IR,N,IA,M)= RL(IR,N,IA,M)
     &                     + E1(IA,IB,IR,IO)*DD(IO,N,IB,M)
 60       CONTINUE
  
C         ------------------------------------
C         2)  V0(IA,M)* = 1, TERME EM W0(IP,N)
C         ------------------------------------
          DO 70 IP=1,NBPN(N)
              DO 80 IG=1,2
                  RL(IP+IPQ0,N,IA,M)= RL(IP+IPQ0,N,IA,M)
     &                          + EF(IA,IB,IO,IG)*DD2(IB,M,IG,IO,N,IP)
 80           CONTINUE
 70       CONTINUE
  
C         ----------------------------------------
C         3)  V0(IA,M)* = 1, TERME EM PHI(IG,MC,N)
C         ------------------------------------
          DO 90 MC=1,NBC
              IG0=IG00+2*(MC-1)
              DO 100 IG=1,2
                  RL(IG+IG0,N,IA,M)= RL(IG+IG0,N,IA,M)
     &                           + EH(IA,IB,IO,IG,MC)*DD(IO,N,IB,M)
100           CONTINUE
 90       CONTINUE
 50   CONTINUE
  
      DO 110 IQ=1,NBPN(M)
          DO 120 IL=1,2
C             ------------------------------------
C             4)  W0(IQ,M)* = 1, TERME EM U0(IR,N)
C             ------------------------------------
              DO 130 IR=1,2
                  RL(IR,N,IQ+IPQ0,M)= RL(IR,N,IQ+IPQ0,M)
     &                          + EF(IR,IO,IB,IL)*DD2(IO,N,IL,IB,M,IQ)
130           CONTINUE
  
C             -------------------------------------
C             5A)  W0(IQ,M)* = 1, TERME EM W0(IP,N)
C             -------------------------------------
              DO 140 IP=1,NBPN(N)
                  DO 150 IG=1,2
                      RL(IP+IPQ0,N,IQ+IPQ0,M)= RL(IP+IPQ0,N,IQ+IPQ0,M)
     &                    + EFF(IB,IO,IG,IL)*D2D2(IG,IO,IP,IL,IB,IQ,NM)
150               CONTINUE
140           CONTINUE
  
C             -----------------------------------------
C             6A)  W0(IQ,M)* = 1, TERME EM PHI(IG,MC,N)
C             -----------------------------------------
              DO 160 MC=1,NBC
                  IG0=IG00+2*(MC-1)
                  DO 170 IG=1,2
                      RL(IG+IG0,N,IQ+IPQ0,M)= RL(IG+IG0,N,IQ+IPQ0,M)
     &                        + EFH(IB,IO,IL,IG,MC)*DD2(IO,N,IL,IB,M,IQ)
170               CONTINUE
160           CONTINUE
120       CONTINUE
110   CONTINUE
  
      DO 180 LC=1,NBC
          IL0= IG00+2*(LC-1)
          DO 190 IL=1,2
              IIL= IL+IL0
C             ----------------------------------------
C             7)  PHI(IL,LC,M)* = 1, TERME EM U0(IR,N)
C             ----------------------------------------
              DO 200 IR=1,2
                  RL(IR,N,IIL,M)= RL(IR,N,IIL,M)
     &                        + EH(IR,IO,IB,IL,LC)*DD(IO,N,IB,M)
200           CONTINUE
  
C             -----------------------------------------
C             8A)  PHI(IL,LC,M)* = 1, TERME EM W0(IP,N)
C             -----------------------------------------
              DO 210 IP=1,NBPN(N)
                  DO 220 IG=1,2
                      RL(IP+IPQ0,N,IIL,M)= RL(IP+IPQ0,N,IIL,M)
     &                        + EFH(IO,IB,IG,IL,LC)*DD2(IB,M,IO,IG,N,IP)
220               CONTINUE
210           CONTINUE
  
C             ---------------------------------------------
C             9A)  PHI(IL,LC,M)* = 1, TERME EM PHI(IG,MC,N)
C             ---------------------------------------------
              DO 230 MC=1,NBC
                  IG0=IG00+2*(MC-1)
                  DO 240 IG=1,2
                      RL(IG+IG0,N,IIL,M)= RL(IG+IG0,N,IIL,M)
     &                            + EHH(IB,IO,IG,MC,IL,LC)*DD(IO,N,IB,M)
240               CONTINUE
230           CONTINUE
190       CONTINUE
180   CONTINUE
  
C     '''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
 40   CONTINUE 
 30   CONTINUE
C     '''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
  
C     --------------------------
C     SOMMATION DES TERMES EN E3
C     --------------------------
  
      DO 250 IQ=1,NBPN(M)
          DO 260 IL=1,2
C             -------------------------------------
C             5B)  W0(IQ,M)* = 1, TERME EN W0(IP,N)
C             -------------------------------------
              DO 270 IP=1,NBPN(N)
                  DO 280 IR=1,2
                      RL(IP+IPQ0,N,IQ+IPQ0,M)= RL(IP+IPQ0,N,IQ+IPQ0,M)
     &                               + E3TT(IR,IL)*D1D1(IR,N,IP,IL,M,IQ)
280               CONTINUE
270           CONTINUE
  
C             -----------------------------------------
C             6B)  W0(IQ,M)* = 1, TERME EN PHI(IG,MC,N)
C             -----------------------------------------
              DO 290 MC=1,NBC
                  IG0=IG00+2*(MC-1)
                  DO 300 IG=1,2
                      RL(IG+IG0,N,IQ+IPQ0,M)= RL(IG+IG0,N,IQ+IPQ0,M)
     &                                 + E3MT(IG,MC,IL)*PD1(N,IL,M,IQ)
300               CONTINUE
290           CONTINUE
260       CONTINUE
250   CONTINUE
  
      DO 310 LC=1,NBC
          IL0= IG00+2*(LC-1)
          DO 320 IL=1,2
              IIL= IL+IL0
C             -----------------------------------------
C             8B)  PHI(IL,LC,M)* = 1, TERME EN W0(IP,N)
C             -----------------------------------------
              DO 330 IP=1,NBPN(N)
                  DO 340 IR=1,2
                      RL(IP+IPQ0,N,IIL,M)= RL(IP+IPQ0,N,IIL,M)
     &                              + E3MT(IL,LC,IR)*PD1(M,IR,N,IP)
340               CONTINUE
330           CONTINUE
  
C             ---------------------------------------------
C             9B)  PHI(IL,LC,M)* = 1, TERME EN PHI(IG,MC,N)
C             ---------------------------------------------
              DO 350 MC=1,NBC
                  IG0=IG00+2*(MC-1)
                  DO 360 IG=1,2
                      RL(IG+IG0,N,IIL,M)= RL(IG+IG0,N,IIL,M)
     &                               + E3MM(IG,MC,IL,LC)*PP(N,M)
360               CONTINUE
350           CONTINUE
320       CONTINUE
310   CONTINUE
 
C     '''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
20    CONTINUE 
10    CONTINUE
C     '''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
      IPQ=IG00+2
      K = 0
      DO 470 II1 = 1,NBNE
        DO 480 JJ1 = 1,IPQ
          DO 490 II2 = 1,II1
             DO 500 JJ2 = 1,IPQ
               IF (((II2-1)*IPQ+JJ2) .LE. ((II1-1)*IPQ+JJ1)) THEN
                  K = K+1
                  AE(K) = RL(JJ1,II1,JJ2,II2)
               END IF
500          CONTINUE
490        CONTINUE
480     CONTINUE
470   CONTINUE

  
      RETURN
      END
