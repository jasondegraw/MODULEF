      SUBROUTINE P0PREF (X,Y,Z,NBNE,DTAUN,D2TAUN,
     &                   NBP,NBPN,NBI,P0,D1P0,D2P0,
     &                   PREF,D1PREF,D2PREF)
C                                                                $     *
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
C     BUT:         LES FONCTIONS D'INTERPOLATION P0 DEFINIES SUR       *
C                  L'ELEMENT DE REFERENCE DANS LE SP ELEMENT SONT      *
C                  TELLES QUE LES DERIVEES PAR RAPPORT AUX VARIABLES   *
C                  DE REFERENCE SONT CONTINUES AUX NOEUDS, NOUS        *
C                  VOULONS DES FONCTIONS P TELLES QUE LES DERIVEES     *
C                  PAR RAPPORT AUX VARIABLES REELLES SOIENT CONTINUES. *
C                                                                      *
C                  CALCULE LES VALEURS AUX POINTS D'INTEGRATION DES    *
C                  VERITABLES FONCTIONS P POUR UN ELEMENT REEL DONNE,  *
C                  ET DE LEURS DERIVEES PAR RAPPORT AUX VARIABLES      *
C                  DE REFERENCES.                                      *
C                                                                $     *
C***********************************************************************
C***********************************************************************
C                                                                      *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     VARIABLES D'ENTREE:                                              *
C     ------------------                                               *
C     X,Y,Z: COORDONNEES DES NOEUDS                                    *
C     NBNE: NOMBRE DE NOEUDS DE L'ELEMENT                              *
C     DTAUN,D2TAUN: DERIVEES 1ERES ET 2NDES DE TAU AUX NOEUDS          *
C     NBP: NOMBRE MAXIMUM DE DDL POUR U3 PAR NOEUD                     *
C     NBPN: NOMBRE DE FONCTIONS P PAR NOEUD                            *
C     NBI: NOMBRE DE POINTS D'INTEGRATION                              *
C     P0,D1P0,D2P0: VALEUR DES FONCTIONS D'INTERPOLATION P ET DE       *
C          LEURS DERIVEES 1ERES ET 2NDES AUX POINTS D'INTEGRATION      *
C          PAR RAPPORT AUX VARIABLES NODALES DE REFERENCE              *
C                                                                      *
C     VARIABLE DE SORTIE:                                              *
C     ------------------
C     PREF,D1PREF,D2PREF: VALEUR DES FONCTIONS D'INTERPOLATION P ET    *
C          DE LEURS DERIVEES 1ERES ET 2NDES AUX POINTS D'INTEGRATION   *
C          PAR RAPPORT AUX VARIABLES NODALES REELLES                   *
C                                                                      *
C     VARIABLES INTERNES:                                              *
C     ------------------                                               *
C     J: MATRICE JACOBIENNE                                            *
C     DJ: DERIVEE DE LA MATRICE JACOBIENNE                             *
C                                                                $     *
C     ''''''''''''''''DECLARATION DES VARIABLES'''''''''''''''''''     *
C     VARIABLES:                                                       *
C                                                                      *
C                  ..................................... EN ENTREE     *
C                                                                      *
      REAL         X(*),Y(*),Z(*)  
      INTEGER      NBNE,NBP,NBI
      DOUBLE PRECISION DTAUN(2,NBNE,NBNE),D2TAUN(2,2,NBNE,NBNE),
     &             P0(NBNE,NBP,NBI),D1P0(2,NBNE,NBP,NBI),
     &             D2P0(2,2,NBNE,NBP,NBI)
      INTEGER      NBPN(NBNE)
C                                                                      *
C                  ..................................... EN SORTIE     *
C                                                                      *
      DOUBLE PRECISION PREF(NBNE,NBP,NBI),D1PREF(2,NBNE,NBP,NBI),
     &            D2PREF(2,2,NBNE,NBP,NBI)
C                                                                      *
C                  ...................................... INTERNES     *
C                                                                      *
      DOUBLE PRECISION J(2,2),DJ(2,2,2),C1(3,2),C2(3,3)
      INTEGER      IA,IB,IG,IP,IQ,N,M
      INTEGER      NI,IP1,IP3,IQ3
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

      CALL DINVEC(PREF,NBNE*NBP*NBI)
      CALL DINVEC(D1PREF,2*NBNE*NBP*NBI)
      CALL DINVEC(D2PREF,4*NBNE*NBP*NBI)

C''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''
      DO 210 M= 1,NBNE  

C         -------------------------------------------------
C         POUR IP=1 LES FONCTIONS P0 ET PREF SONT LES MEMES
C         -------------------------------------------------
          DO 10 NI= 1,NBI
              PREF(M,1,NI)= P0(M,1,NI)
              DO 20 IA= 1,2
                  D1PREF(IA,M,1,NI)= D1P0(IA,M,1,NI)
                  DO 30 IB= 1,2
                    D2PREF(IA,IB,M,1,NI)= D2P0(IA,IB,M,1,NI)
 30               CONTINUE 
 20           CONTINUE
 10       CONTINUE

C         -----------------
C         CALCUL DE J ET DJ
C         -----------------
          CALL DINVEC(J,4)
          CALL DINVEC(DJ,8)
          DO 40 N= 1,NBNE
                  DO 60 IA= 1,2
                      J(IA,1)= J(IA,1) + DTAUN(IA,N,M)*X(N)
                      J(IA,2)= J(IA,2) + DTAUN(IA,N,M)*Y(N)
                      DO 70 IB= 1,2
                          DJ(IA,IB,1)= DJ(IA,IB,1)
     &                                + D2TAUN(IA,IB,N,M)*X(N)
                          DJ(IA,IB,2)= DJ(IA,IB,2)
     &                                + D2TAUN(IA,IB,N,M)*Y(N)
 70                   CONTINUE
 60               CONTINUE
 40       CONTINUE
  
C         -----------------------------------------------
C         CALCUL DES VALEURS DES FONCTIONS P POUR IP= 2,3
C         -----------------------------------------------
          DO 80 IP= 2,3
              IP1= IP-1
              DO 90 NI= 1,NBI
                  PREF(M,IP,NI)= J(1,IP1)*P0(M,2,NI)
     &                         + J(2,IP1)*P0(M,3,NI)
                  DO 100 IA= 1,2
                      D1PREF(IA,M,IP,NI)= J(1,IP1)*D1P0(IA,M,2,NI)
     &                                  + J(2,IP1)*D1P0(IA,M,3,NI)
                      DO 110 IB= 1,2
                        D2PREF(IA,IB,M,IP,NI)= 
     &                                    J(1,IP1)*D2P0(IA,IB,M,2,NI)
     &                                  + J(2,IP1)*D2P0(IA,IB,M,3,NI)
110                   CONTINUE
100               CONTINUE
 90           CONTINUE
 80       CONTINUE
  
          IF (NBPN(M).GT.3) THEN
C         '''''''''''''''''''''''''''''''''''''''''''''''''''''''''

C         ------------
C         CALCUL DE C1
C         ------------
          DO 120 IG=1,2
              C1(1,IG)= 0.5D0*(DJ(1,2,IG)+DJ(2,1,IG))
              C1(2,IG)= DJ(1,1,IG)
              C1(3,IG)= DJ(2,2,IG)
120       CONTINUE

C         ------------
C         CALCUL DE C2
C         ------------
          C2(1,1)= J(1,1)*J(2,2) + J(1,2)*J(2,1)
          C2(1,2)= J(1,1)*J(2,1)
          C2(1,3)= J(1,2)*J(2,2)
          C2(2,1)= 2.D0*J(1,1)*J(1,2)
          C2(2,2)= J(1,1)**2
          C2(2,3)= J(1,2)**2
          C2(3,1)= 2.D0*J(2,1)*J(2,2)
          C2(3,2)= J(2,1)**2
          C2(3,3)= J(2,2)**2

C         ----------------------------------
C         CALCUL DES VALEURS DES FONCTIONS P
C         ----------------------------------
          DO 130 IQ= 4,NBPN(M)
          IQ3= IQ-3

              DO 140 NI= 1,NBI
C                 -----------------------------------------------
C                 CALCUL DES VALEURS DES FONCTIONS P POUR IP= 2,3
C                 -----------------------------------------------
                  DO 150 IP= 2,3
                      IP1= IP-1
                      PREF(M,IP,NI)= PREF(M,IP,NI)
     &                             + C1(IQ3,IP1)*P0(M,IQ,NI)
                      DO 160 IA= 1,2
                          D1PREF(IA,M,IP,NI)= D1PREF(IA,M,IP,NI)
     &                             + C1(IQ3,IP1)*D1P0(IA,M,IQ,NI)
                          DO 170 IB= 1,2
                            D2PREF(IA,IB,M,IP,NI)= D2PREF(IA,IB,M,IP,NI)
     &                             + C1(IQ3,IP1)*D2P0(IA,IB,M,IQ,NI)
170                       CONTINUE
160                   CONTINUE
150               CONTINUE

C                 -----------------------------------------------
C                 CALCUL DES VALEURS DES FONCTIONS P POUR IP= 4,6
C                 -----------------------------------------------
                  DO 180 IP= 4,NBPN(M)
                      IP3= IP-3
                      PREF(M,IP,NI)= PREF(M,IP,NI)
     &                             + C2(IQ3,IP3)*P0(M,IQ,NI)
                      DO 190 IA= 1,2
                          D1PREF(IA,M,IP,NI)= D1PREF(IA,M,IP,NI)
     &                             + C2(IQ3,IP3)*D1P0(IA,M,IQ,NI)
                          DO 200 IB= 1,2
                            D2PREF(IA,IB,M,IP,NI)= D2PREF(IA,IB,M,IP,NI)
     &                             + C2(IQ3,IP3)*D2P0(IA,IB,M,IQ,NI)
 200                      CONTINUE
 190                  CONTINUE
 180              CONTINUE
 140          CONTINUE
 130      CONTINUE

C         '''''''''''''''''''''''''''''''''''''''''''''''''''''''''
          END IF 

C         '''''''''''''''''''''''''''''''''''''''''''''''''''''''''
 210  CONTINUE

      RETURN
      END
