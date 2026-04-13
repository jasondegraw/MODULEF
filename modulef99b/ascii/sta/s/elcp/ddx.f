      SUBROUTINE DDX(J1,T1,T2,NBNE,NBP,NBPN,
     &               DPHI,D1PREF,D2PREF,
     &               DPHIX,D1PX,D2PX)
C                                                                      *
C***********************************************************************
C     UNIVERSITE DE BRETAGNE OCCIDENTALE   ---   I.U.T. DE LORIENT     *
C***********************************************************************
C  LABORATOIRE DE GENIE MECANIQUE ET PRODUCTIQUE      TEL 97.05.94.11  *
C          CENTRE DE GENIE INDUSTRIEL  56520 GUIDEL-PLAGES             *
C***********************************************************************

C***********************************************************************
C                                                                      *
C     DATE:        19/10/89                                            *
C                                                                      *
C     AUTEUR:      J-P HILY                                            *
C                                                                $     *
C     BUT:    CALCULE LES VALEURS AUX POINTS D'INTEGRATION DES         *
C             DERIVEES PREMIERES ET SECONDES DES FONCTIONS             *
C             D'INTERPOLATION PAR RAPPORT AUX VARIABLES REELLES        *
C             A PARTIR DES VALEURS AUX POINTS D'INTEGRATION DES        *
C             DERIVEES PREMIERES ET SECONDES DES FONCTIONS             *
C             D'INTERPOLATION PAR RAPPORT AUX VARIABLES DE             *
C             REFERENCE ET DES MATRICES DE LA TRANSFORMATION           *
C             GEOMETRIQUE (CALCULEES PAR LE SP TRANSFO).               *
C                                                                $     *
C***********************************************************************

C***********************************************************************
C                                                                $     *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     VARIABLES D'ENTREE:                                              *
C     ------------------                                               *
C     NBNE: NOMBRE DE NOEUDS PAR ELEMENT                               *
C     NBP: NOMBRE MAXIMUM DE DDL POUR U3 PAR NOEUD                     *
C     NBPN: NOMBRE DE FONCTIONS P PAR NOEUD                            *
C     DPHI: VALEUR DES DERIVEES 1ERES SUR L'ELEMENT DE REFERENCE       *
C           DES FONCTIONS D'INTERPOLATION PHI AU POINT VOULU           *
C     D1PREF,D2PREF: VALEURS DES DERIVEES 1ERES ET 2NDES SUR           *
C                    L'ELEMENT DE REFERENCE DES FONCTIONS              *
C                    D'INTERPOLATION P PAR RAPPORT AUX VARIABLES       *
C                    NODALES REELLES AU POINT VOULU                    *
C                                                                      *
C     VARIABLES DE SORTIE:                                             *
C     -------------------                                              *
C     DPHIX: DERIVEES DE PHI PAR RAPPORT A X ET Y POUR UN              *
C            ELEMENT REEL                                              *
C     D1PX,D2PX: DERIVEES 1ERES ET 2NDES DE P PAR RAPPORT A            *
C                X ET Y POUR UN ELEMENT REEL                           *
C                                                                $     *
C     '''''''''''''''''''DECLARATION DES VARIABLES''''''''''''''''     *
C     VARIABLES:                                                       *
C                                                                      *
C                  ..................................... EN ENTREE     *
C                                                                      *
      DOUBLE PRECISION J1(2,2),T1(2,2,2),T2(2,2,2,2)
      INTEGER     NBNE,NBP
      INTEGER     NBPN(NBNE)
      DOUBLE PRECISION DPHI(2,NBNE),
     &            D1PREF(2,NBNE,NBP),D2PREF(2,2,NBNE,NBP)
C                                                                      *
C                  ..................................... EN SORTIE     *
C                                                                      *
      DOUBLE PRECISION DPHIX(2,NBNE),
     &            D1PX(2,NBNE,NBP),D2PX(2,2,NBNE,NBP)
C                                                                $     *
C                  ...................................... INTERNES     *
C                                                                      *
      INTEGER     N,IP
      INTEGER     IA,IB,IG,ID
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
C     !24/12/91!  TATHI     !ADAPTATION MODULEF-PLAQUE EPAISSE   !     *
C     !        !            !                                    !     *
C                                                               $$     *
C                                                                      *
C***********************************************************************

C***********************************************************************
C                                                                      *
C     CORPS DU PROGRAMME:                                              *
C                                                                      *
C----------------------------------------------------------------------*
  
      CALL DINVEC(DPHIX,2*NBNE)
      CALL DINVEC(D1PX,2*NBNE*NBP)
      CALL DINVEC(D2PX,4*NBNE*NBP)
  
      DO 10 N=1,NBNE
  
          DO 20 IA=1,2
              DO 30 IB=1,2
  
                  DPHIX(IA,N)= DPHIX(IA,N) + J1(IA,IB)*DPHI(IB,N)
  
                  DO 40 IP=1,NBPN(N)
                      D1PX(IA,N,IP)= D1PX(IA,N,IP)
     &                           + J1(IA,IB)*D1PREF(IB,N,IP)
 
                      DO 50 IG=1,2
                          D2PX(IA,IB,N,IP)= D2PX(IA,IB,N,IP)
     &                                  + T1(IA,IB,IG)*D1PREF(IG,N,IP)
                          DO 60 ID=1,2
                              D2PX(IA,IB,N,IP)= D2PX(IA,IB,N,IP)
     &                              + T2(IA,IB,IG,ID)*D2PREF(IG,ID,N,IP)
 60                       CONTINUE
 50                   CONTINUE
 40               CONTINUE
 30           CONTINUE
 20       CONTINUE
 10   CONTINUE
  
      RETURN
      END
