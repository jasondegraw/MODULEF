      SUBROUTINE VALINT (NBNE,XN,NBP,NBPN,NBI,XI,PI,
     &                   TAUMAT,PHIMAT,PMAT,LSMAT,
     &                   DTAUN,D2TAUN,DTAU,D2TAU,PHI,DPHI,
     &                   P0,D1P0,D2P0,LS)
C***********************************************************************
C     UNIVERSITE DE BRETAGNE OCCIDENTALE   ---   I.U.T. DE LORIENT     *
C***********************************************************************
C  LABORATOIRE DE GENIE MECANIQUE ET PRODUCTIQUE      TEL 97.05.94.11  *
C          CENTRE DE GENIE INDUSTRIEL  56520 GUIDEL-PLAGES             *
C***********************************************************************
C***********************************************************************
C                                                                      *
C     DATE:        30/01/91                                            *
C                                                                $     *
C     AUTEUR:      J-P HILY                                            *
C                                                                $     *
C     BUT:         INITIALISATION DES TABLEAUX CONTENANT LES           *
C                  VALEURS DES FONCTIONS D'INTERPOLATION ET LEURS      *
C                  DERIVEES AUX POINTS D'INTEGRATION                   *
C                                                                $     *
C***********************************************************************
C***********************************************************************
C                                                                      *
C                                                                $     *
C     ''''''''''''''DECLARATION DES VARIABLES'''''''''''''''''''''     *
C     CONSTANTES:                                                      *
C     ----------                                                       *
C     NDRI,NDRJ: DEGRE MAXIMUM EN KSI ET ETA DES POLYNOMES             *
C                D'INTERPOLATION,DOIVENT ETRE LES MEMES                *
C                DANS LES DIFFERENTS SOUS-PROGRAMMES.                  *
C                                                                      *
C     VARIABLES D'ENTREE:                                              *
C     -----------------                                                *
C     NBNE: NOMBRE DE NOEUDS PAR ELEMENT                               *
C     XN: COORDONNEES DES NOEUDS DE L'ELEMENT DE REFERENCE             *
C     NBP: NOMBRE MAXIMUM DE FONCTIONS P                               *
C     NBPN: NOMBRE DE FONCIONS P PAR NOEUD                             *
C     NBI: NOMBRE DE POINTS D'INTEGRATION                              *
C     XI,PI: COORDONNEES DES POINTS ET POIDS D'INTEGRATION             *
C     TAUMAT,PHIMAT,PMAT,LSMAT: MATRICES REPRESENTANT LES              *
C                    FONCTIONS D'INTERPOLATION                         *
C                                                                      *
C     VARIABLES DE SORTIE:                                             *
C     -------------------                                              *
C     DTAUN,D2TAUN: VALEUR DES DERIVEES 1ERES ET 2NDES DES             *
C                   FONCTIONS TAU AUX NOEUDS                           *
C     DTAU,D2TAU: VALEUR DE DERIVEES 1ERES ET 2NDES DES FONCTIONS      *
C                 D'INTERPOLATION TAU AUX POINTS D'INTEGRATION         *
C     PHI,DPHI: VALEUR DES FONCTIONS D'INTERPOLATION PHI ET DE LEURS   *
C               DERIVEES 1ERES AUX POINTS D'INTEGRATION                *
C     P0,D1P0,D2P0: VALEUR DES FONCTIONS D'INTERPOLATION P ET LEURS    *
C                   DERIVEES 1ERES ET 2NDES AUX POINTS D'INTEGRATION   *
C     LS: VALEUR DES FONCTIONS D'INTEGRATION LS AUX POINTS             *
C         D'INTEGRATION                                                *
C                                                                      *
C     VARIABLES INTERNES:                                              *
C     ------------------                                               *
C     DTAUMAT,D2TAUMAT,DPHIMAT,D1PMAT,D2PMAT: MATRICES REPRESENTANT    *
C         LES DERIVEES 1ERES ET 2NDES DES FONCTIONS D'INTERPOLATION    *
C     N,NP: NUMEROS DE NOEUD ET DE FONCTION P                          *
C     NI: NUMERO DE POINT D'INTEGRATION                                *
C     IA,IB: INDICES DE DIRECTION                                      *
C                                                                $     *
C     '''''''''''''''''DECLARATION DES VARIABLES'''''''''''''''''      *
C                                                                      *
C     CONSTANTES:                                                      *
C                                                                      *
      INTEGER     NDRI,NDRJ 
      PARAMETER   (NDRI=5, NDRJ=5)
C                                                                $     *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     VARIABLES:                                                       *
C                                                                      *
C                  ..................................... EN ENTREE     *
C                                                                      *
      INTEGER      NBNE    
      DOUBLE PRECISION XN(2,NBNE)
      INTEGER     NBP,NBPN(NBNE),NBI
      DOUBLE PRECISION XI(2,NBI),PI(NBI)
      DOUBLE PRECISION TAUMAT(0:NDRI,0:NDRJ,NBNE),
     &                 PHIMAT(0:NDRI,0:NDRJ,NBNE),
     &                 PMAT(0:NDRI,0:NDRJ,NBNE,NBP),
     &                 LSMAT(0:NDRI,0:NDRJ,NBNE)
C                                                                      *
C                  ..................................... EN SORTIE     *
C                                                                      *
      DOUBLE PRECISION DTAUN(2,NBNE,NBNE),D2TAUN(2,2,NBNE,NBNE)
      DOUBLE PRECISION DTAU(2,NBNE,NBI),D2TAU(2,2,NBNE,NBI),
     &                 PHI(NBNE,NBI),DPHI(2,NBNE,NBI),
     &                 P0(NBNE,NBP,NBI),D1P0(2,NBNE,NBP,NBI),
     &                 D2P0(2,2,NBNE,NBP,NBI),LS(NBNE,NBI)
C                                                                $     *
C                  ...................................... INTERNES     *
C                                                                      *
      DOUBLE PRECISION DTAUMAT(0:NDRI,0:NDRJ,2),
     &                 D2TAUMAT(0:NDRI,0:NDRJ,2,2),
     &                 DPHIMAT(0:NDRI,0:NDRJ,2),
     &            D1PMAT(0:NDRI,0:NDRJ,2),D2PMAT(0:NDRI,0:NDRJ,2,2)
      INTEGER     N,NP,NI,IA,IB,M
      DOUBLE PRECISION VALEUR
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
C     !23/12/91!  TATHI     !ADAPTATION MODULEF-PLAQUE EPAISSE   !     *
C                                                                      *
C                                                               $$     *
C                                                                      *
C***********************************************************************

C***********************************************************************
C                                                                      *
C     CORPS DU PROGRAMME:                                              *
C                                                                      *
C----------------------------------------------------------------------*

      DO N= 1,NBNE

C         -----------------------------------
C         CALCUL DES DERIVEES POUR TAU ET PHI
C         -----------------------------------
          CALL DERIVE(TAUMAT(0,0,N),DTAUMAT)
          CALL DERIVE(DTAUMAT(0,0,1),D2TAUMAT(0,0,1,1))
          CALL DERIVE(DTAUMAT(0,0,2),D2TAUMAT(0,0,1,2))
          CALL DERIVE(PHIMAT(0,0,N),DPHIMAT)

C         -----------------------------------------
C         CALCUL DES VALEURS DE REFERENCE POUR TAU
C         AUX NOEUDS
C         -----------------------------------------
          DO M= 1,NBNE
              DO IA= 1,2
                  DTAUN(IA,N,M)= VALEUR(DTAUMAT(0,0,IA),XN(1,M))
                  DO IB= 1,2
                      D2TAUN(IA,IB,N,M)= VALEUR
     &                                  (D2TAUMAT(0,0,IB,IA),XN(1,M))
                  END DO
              END DO
          END DO

C         ----------------------------------------------------
C         CALCUL DES VALEURS DE REFERENCE POUR TAU, PHI ET LS 
C         AUX POINTS D'INTEGRATION
C         ----------------------------------------------------
          DO NI= 1,NBI
              DO IA= 1,2
                  DTAU(IA,N,NI)= VALEUR(DTAUMAT(0,0,IA),XI(1,NI))
                  DO IB= 1,2
                      D2TAU(IA,IB,N,NI)= VALEUR
     &                                  (D2TAUMAT(0,0,IB,IA),XI(1,NI))
                  END DO
              END DO

              PHI(N,NI)= VALEUR(PHIMAT(0,0,N),XI(1,NI))
              DPHI(1,N,NI)= VALEUR(DPHIMAT(0,0,1),XI(1,NI))
              DPHI(2,N,NI)= VALEUR(DPHIMAT(0,0,2),XI(1,NI))
              LS(N,NI)= VALEUR(LSMAT(0,0,N),XI(1,NI))
          END DO
  
          DO NP= 1,NBPN(N)
C             --------------------------
C             CALCUL DES DERIVEES POUR P
C             --------------------------
              CALL DERIVE(PMAT(0,0,N,NP),D1PMAT)
              CALL DERIVE(D1PMAT(0,0,1),D2PMAT(0,0,1,1))
              CALL DERIVE(D1PMAT(0,0,2),D2PMAT(0,0,1,2))

C             --------------------------------------
C             CALCUL DES VALEURS DE REFERENCE POUR P
C             --------------------------------------
              DO NI= 1,NBI
                  P0(N,NP,NI)= VALEUR(PMAT(0,0,N,NP),XI(1,NI))
                  D1P0(1,N,NP,NI)= VALEUR(D1PMAT(0,0,1),XI(1,NI))
                  D1P0(2,N,NP,NI)= VALEUR(D1PMAT(0,0,2),XI(1,NI))
                  D2P0(1,1,N,NP,NI)= VALEUR(D2PMAT(0,0,1,1),XI(1,NI))
                  D2P0(1,2,N,NP,NI)= VALEUR(D2PMAT(0,0,2,1),XI(1,NI))
                  D2P0(2,1,N,NP,NI)= VALEUR(D2PMAT(0,0,1,2),XI(1,NI))
                  D2P0(2,2,N,NP,NI)= VALEUR(D2PMAT(0,0,2,2),XI(1,NI))
              END DO
          END DO
  
      END DO
  
      RETURN
      END
