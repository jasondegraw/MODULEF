      SUBROUTINE ELEMEN (NBNE,NBP,NBI,TAUMAT,
     &                    PHIMAT,PMAT,LSMAT,XN,XI,PI,
     &                    DTAUN,D2TAUN,DTAU,D2TAU,PHI,DPHI,
     &                    NBPN,P0,D1P0,D2P0,LS)
C                                                                $     *
C***********************************************************************
C     UNIVERSITE DE BRETAGNE OCCIDENTALE   ---   I.U.T. DE LORIENT     *
C***********************************************************************
C  LABORATOIRE DE GENIE MECANIQUE ET PRODUCTIQUE      TEL 97.05.94.11  *
C          CENTRE DE GENIE INDUSTRIEL  56520 GUIDEL-PLAGES             *
C***********************************************************************

C***********************************************************************
C                                                                      *
C     DATE:     30/01/91                                               *
C                                                                $     *
C     AUTEUR:   J-P HILY                                               *
C                                                                $     *
C     BUT:      CHOIX DES FONCTIONS D''INTERPOLATION ET DES            *
C               POINTS D''INTEGRATION                                  *
C                                                                $     *
C     MODIFICATIONS:                                                   *
C     !  DATE  !  AUTEUR   !              BUT                    !     *
C     !----------------------------------------------------------!     *
C     !20/12/91! B. TATHI  !ADAPTATION MODULEF-PLAQUE EPAISSE    !     *
C     !        !           !                                     !     *
C                                                                $     *
C***********************************************************************

C***********************************************************************
C                                                                      *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     CONSTANTES:                                                      *
C     ----------                                                       *
C     NDRI,NDRJ: DEGRE MAXIMUM EN KSI ET ETA DES POLYNOMES             *
C                D'INTERPOLATION DOIVENT ETRE LES MEME DANS LES        *
C                DIFFERENTS SOUS-PROGRAMMES                            *
C                                                                      *
C     VARIABLES D'ENTREE:                                              *
C     ------------------                                               *
C     NBNE: NOMBRE DE NOEUDS PAR ELEMENT                               *
C     NBP:  NOMBRE MAXIMUM DE DDL POUR U3 PAR NOEUD                    *
C     NBI:  NOMBRE DE POINTS D'INTEGRATION                             *
C                                                                      *
C     VARIABLES DE SORTIE:                                             *
C     -------------------                                              *
C     XN: COORDONNEES DES NOEUDS DE L'ELEMENT DE REFERENCE             *
C     PHIMAT: MATRICE REPRESENTANT LES FONCTIONS D'INTERPOLATION       *
C     TAUMAT:     "            "                                       *
C     PMAT:       "            "                                       *
C     DTAUN,D2TAUN: VALEUR DES DERIVEES 1ERES ET 2NDES DES             *
C                   FONCTIONS D'INTERPOLATION TAU AUX NOEUDS           *
C     DTAU,D2TAU: VALEUR DES DERIVEES 1ERES ET 2NDES DES FONCTIONS     *
C                 D'INTERPOLATION TAU AUX POINTS D'INTERPOLATION       *
C     PHI,DPHI: VALEUR DES FONCTIONS D'INTERPOLATION PHI ET DE         *
C               LEURS DERIVEES AUX POINTS D'INTEGRATION                *
C     NBPN: NOMBRE DE FONCIONS P PAR NOEUD                             *
C     P0,D1P0,D2P0: VALEUR DES FONCTIONS D'INTERPOLATION P ET DE       *
C          LEURS DERIVEES 1ERES ET 2NDES AUX POINTS D'INTEGRATION      *
C                                                                $     *
C     '''''''''''''''''''''''''''''''''''''''''''''''''''''''''''      *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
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
      INTEGER      NBNE,NBP,NBI
C                  ..................................... EN SORTIE     *
C                                                                      *
      DOUBLE PRECISION  PHIMAT(0:NDRI,0:NDRJ,NBNE),
     &             TAUMAT(0:NDRI,0:NDRJ,NBNE),
     &             PMAT(0:NDRI,0:NDRJ,NBNE,NBP),
     &             LSMAT(0:NDRI,0:NDRJ,NBNE),XN(2,NBNE),XI(2,NBI),
     &             DTAUN(2,NBNE,NBNE),D2TAUN(2,2,NBNE,NBNE),
     &             DTAU(2,NBNE,NBI),D2TAU(2,2,NBNE,NBI),
     &             PI(NBI),PHI(NBNE,NBI),DPHI(2,NBNE,NBI)
      INTEGER      NBPN(NBNE)
      DOUBLE PRECISION  P0(NBNE,NBP,NBI),D1P0(2,NBNE,NBP,NBI),
     &             D2P0(2,2,NBNE,NBP,NBI),LS(NBNE,NBI)

C                                                                $     *
C***********************************************************************

C***********************************************************************
C                                                                      *
C     CORPS DU PROGRAMME:                                              *
C                                                                      *
C----------------------------------------------------------------------*

      IF (NBNE.EQ.4 .OR. NBNE.EQ.8) THEN
              XN(1,1)= -1.D0
              XN(2,1)= -1.D0
              XN(1,2)= 1.D0
              XN(2,2)= -1.D0
              XN(1,3)= 1.D0
              XN(2,3)= 1.D0
              XN(1,4)= -1.D0
              XN(2,4)= 1.D0
              IF (NBNE.EQ.8) THEN
                  XN(1,5)= 0.D0
                  XN(2,5)= -1.D0
                  XN(1,6)= 1.D0
                  XN(2,6)= 0.D0
                  XN(1,7)= 0.D0
                  XN(2,7)= 1.D0
                  XN(1,8)= -1.D0
                  XN(2,8)= 0.D0
              END IF
      END IF
C     ---------------------------------------
C     CHOIX DES FONCTIONS D'INTERPOLATION TAU
C     ---------------------------------------
      CALL INTEPO(NBNE,TAUMAT)

C     ---------------------------------------
C     CHOIX DES FONCTIONS D'INTERPOLATION PHI
C     ---------------------------------------
      CALL INTEPO(NBNE,PHIMAT)

C     --------------------------------------
C     CHOIX DES FONCTIONS D'INTERPOLATION LS
C     --------------------------------------
      CALL INTEPO(NBNE,LSMAT)

C     -------------------------------------
C     CHOIX DES FONCTIONS D'INTERPOLATION P
C     ON UTILISE LES FONCTIONS DE TYPE HERMITE
C     ----------------------------------------
      CALL INTEPP(NBNE,NBP,NBPN,PMAT)

C     --------------------
C     POINTS D'INTEGRATION
C    ---------------------
      CALL PTINT (NBI,XI,PI)

C     -------------------------------------------
C     CALCUL DES VALEURS AUX POINTS D'INTEGRATION
C     -------------------------------------------
      CALL VALINT (NBNE,XN,NBP,NBPN,NBI,XI,PI,
     &             TAUMAT,PHIMAT,PMAT,LSMAT,
     &             DTAUN,D2TAUN,DTAU,D2TAU,PHI,DPHI,
     &             P0,D1P0,D2P0,LS)

      RETURN
      END
