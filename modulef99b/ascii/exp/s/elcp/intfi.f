      SUBROUTINE   INTFI (X,Y,Z,NBNE,NBP,NBPN,NBI,PI,
     &                    DTAU,D2TAU,PHI,DPHI,PREF,D1PREF,D2PREF,
     &                    DPHIX,D1PX,D2PX,
     &                    PP,DD,PD1,DD2,D1D1,D2D2)
C                                                                $     *
C***********************************************************************
C     UNIVERSITE DE BRETAGNE OCCIDENTALE   ---   I.U.T. DE LORIENT     *
C***********************************************************************
C  LABORATOIRE DE GENIE MECANIQUE ET PRODUCTIQUE      TEL 97.05.94.11  *
C          CENTRE DE GENIE INDUSTRIEL  56520 GUIDEL-PLAGES             *
C***********************************************************************
C***********************************************************************
C                                                                      *
C     DATE:        12/10/89                                            *
C                                                                $     *
C     AUTEUR:      J-P HILY                                            *
C                                                                $     *
C     BUT:         CALCUL DES PRODUITS DES FONCTIONS D'INTERPOLATION   *
C                  INTEGRES SUR LA SURFACE DE L'ELEMENT.               *
C                                                                $     *
C***********************************************************************
C***********************************************************************
C                                                                      *
C                                                                      *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     VARIABLES D'ENTREE:                                              *
C     ------------------                                               *
C     X,Y,Z: COORDONNEES DES NOEUDS                                    *
C     NBNE: NOMBRE DE NOEUDS DE L'ELEMENT                              *
C     NBP: NOMBRE MAXIMUM DE DDL POUR U3 PAR NOEUD                     *
C     NBPN: NOMBRE DE FONCTION P POUR CHAQUE NOEUD                     *
C     NBI: NOMBRE DE POINTS D'INTEGRATION                              *
C     PI: POIDS D'INTEGRATION                                          *
C     DTAU,D2TAU: DERIVEES 1ERES ET 2NDES DE TAU,AUX                   *
C                 POINTS D'INTEGRATION                                 *
C     PHI,DPHI: VALEUR DES FONCTIONS D'INTERPOLATION PHI ET DE LEURS   *
C               DERIVEES 1ERES AUX POINTS D'INTEGRATION                *
C     PREF,D1PREF,D2PREF: VALEUR DES FONCTIONS D'INTERPOLATION P ET    *
C          DE LEURS DERIVEES 1ERES ET 2NDES AUX POINTS D'INTEGRATION   *
C          PAR RAPPORT AUX VARIABLES NODALES REELLES                   *
C                                                                      *
C     VARIABLES DE SORTIE:                                             *
C     -------------------                                              *
C     DPHIX: DERIVEES DE PHI PAR RAPPORT A X ET Y POUR UN ELEMENT      *
C            REEL                                                      *
C     D1PX,D2PX: DERIVEES 1ERES ET 2NDES DE P POUR UN ELEMENT REEL     *
C                                                                      *
C     VARIABLES INTERNES:                                              *
C     ------------------                                               *
C     DET,J1,T1,T2: JACOBIEN ET MATRICES DE LA TRANSFORMATION          *
C                   GEOMETRIQUE                                        *
C                                                                      *
C                                                                $     *
C     ''''''''''''''''DECLARATION DES VARIABLES'''''''''''''''''''     *
C     VARIABLES:                                                       *
C                                                                      *
C                  ..................................... EN ENTREE     *
C                                                                      *
      REAL         X(*),Y(*),Z(*) 
      INTEGER      NBNE,NBP,NBI
      DOUBLE PRECISION PI(NBI),DTAU(2,NBNE,NBI),D2TAU(2,2,NBNE,NBI),
     &             PHI(NBNE,NBI),DPHI(2,NBNE,NBI),PREF(NBNE,NBP,NBI),
     &             D1PREF(2,NBNE,NBP,NBI),D2PREF(2,2,NBNE,NBP,NBI)
      INTEGER      NBPN(NBNE)
C                                                                      *
C                  ..................................... EN SORTIE     *
C                                                                      *
      DOUBLE PRECISION DPHIX(2,NBNE), 
     &            D1PX(2,NBNE,NBP),D2PX(2,2,NBNE,NBP),
     &            PP(NBNE,NBNE),DD(2,NBNE,2,NBNE),PD1(NBNE,2,NBNE,NBP),
     &            DD2(2,NBNE,2,2,NBNE,NBP),D1D1(2,NBNE,NBP,2,NBNE,NBP),
     &            D2D2(2,2,NBP,2,2,NBP,NBNE*NBNE)
C                                                                      *
C                                                                $     *
C                  ...................................... INTERNES     *
C                                                                      *
      INTEGER     IA,IB,IG,ID,IP,IQ,N,M,NM,NI
      DOUBLE PRECISION DET,J1(4),T1(8),T2(16),DETPI
C                                                                $     *
C                                                                      *
C***********************************************************************

C***********************************************************************
C                                                                      *
C     VERIFICATION:                                                    *
C                                                                      *
C                                                                $     *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     MODIFICATIONS:                                                   *
C                                                                      *
C     !  DATE  !   AUTEUR   !       BUT                          !     *
C     ------------------------------------------------------------     *
C     !        !            !                                    !     *
C     !23/12/91!   TATHI    !ADAPTATION MODULEF-PLAQUE MODULEF   !     *
C                                                                      *
C                                                               $$     *
C                                                                      *
C***********************************************************************

C***********************************************************************
C                                                                      *
C     CORPS DU PROGRAMME:                                              *
C                                                                      *
C----------------------------------------------------------------------*

C     ---------------
C     INITIALISATIONS
C     ---------------
      CALL DINVEC(PP,NBNE**2)
      CALL DINVEC(DD,4*NBNE**2)
      CALL DINVEC(PD1,2*NBNE**2*NBP)
      CALL DINVEC(DD2,8*NBNE**2*NBP)
      CALL DINVEC(D1D1,4*NBNE**2*NBP**2)
      CALL DINVEC(D2D2,16*NBNE**2*NBP**2)
  
C     ----------------------------------
C     SOMME SUR LES POINTS D'INTEGRATION
C     ----------------------------------
      DO 10 NI=1,NBI
  
C         --------------------------
C         CALCUL DES DERIVEES EN X,Y
C         --------------------------
          CALL TRANSE (X,Y,Z,NBNE,DTAU(1,1,NI),D2TAU(1,1,1,NI),
     &                    DET,J1,T1,T2)
          CALL DDX(J1,T1,T2,NBNE,NBP,NBPN,
     &             DPHI(1,1,NI),D1PREF(1,1,1,NI),D2PREF(1,1,1,1,NI),
     &             DPHIX,D1PX,D2PX)
  
C         -----------------------------------------------------
C         FACTEUR MULTILPICATIF: JACOBIEN X POIDS D'INTEGRATION
C         -----------------------------------------------------
          DETPI=DET*PI(NI)

C         ----------------------------------------
C         SOMMATION POUR LES DIFFERENTES FONCTIONS
C         ----------------------------------------
C         '''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
          DO 20 N=1,NBNE 
          DO 30 M=1,NBNE
C         INDICAGE MANUEL: FORTRAN NE GERE QUE 7 INDICES
          NM= N+NBNE*(M-1) 
C         '''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
  
          PP(N,M)= PP(N,M) + PHI(N,NI)*PHI(M,NI)*DETPI
  
          DO 40 IA=1,2
  
              DO 50 IB=1,2
                  DD(IA,N,IB,M)= DD(IA,N,IB,M)
     &                      + DPHIX(IA,N)*DPHIX(IB,M)*DETPI
 50           CONTINUE
  
              DO 60 IQ=1,NBPN(M)
                  PD1(N,IA,M,IQ)= PD1(N,IA,M,IQ)
     &                          + PHI(N,NI)*D1PX(IA,M,IQ)*DETPI
 
                  DO 70 IB=1,2
  
                      DO 80 IG=1,2
                          DD2(IA,N,IB,IG,M,IQ)= DD2(IA,N,IB,IG,M,IQ)
     &                          + DPHIX(IA,N)*D2PX(IB,IG,M,IQ)*DETPI
 80                   CONTINUE
  
                      DO 90 IP=1,NBPN(N)
                          D1D1(IA,N,IP,IB,M,IQ)= D1D1(IA,N,IP,IB,M,IQ)
     &                          + D1PX(IA,N,IP)*D1PX(IB,M,IQ)*DETPI
                          DO 100 IG=1,2
                              DO 110 ID=1,2
                                  D2D2(IA,IB,IP,IG,ID,IQ,NM)=
     &                               D2D2(IA,IB,IP,IG,ID,IQ,NM)
     &                         + D2PX(IA,IB,N,IP)*D2PX(IG,ID,M,IQ)*DETPI
 110                          CONTINUE
 100                      CONTINUE
  90                  CONTINUE  
  70              CONTINUE  
  60          CONTINUE  
  40      CONTINUE  
  
C         '''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
  30      CONTINUE
  20      CONTINUE
C         '''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
  
  10  CONTINUE

      RETURN
      END
