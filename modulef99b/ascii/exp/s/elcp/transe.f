      SUBROUTINE TRANSE (X,Y,Z,NBNE,DTAU,D2TAU,
     &                    DET,J1,T1,T2)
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
C     BUT:         CALCULE LE JACOBIEN ET LES MATRICES DE TRANSFOR-    *
C                  MATION DES DERIVEES PARTIELLES.                     *
C                                                                $     *
C***********************************************************************
C***********************************************************************
C
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     VARIABLES D'ENTREE:                                              *
C     ------------------                                               *
C     X,Y,Z:COORDONNEES DES NOEUDS                                     *
C     NBNE: NOMBRE DE NOEUDS DE L'ELEMENT                              *
C     DTAU,D2TAU: DERIVEES 1ERES ET 2NDES DE TAU                       *
C                                                                      *
C     VARIABLES DE SORTIE:                                             *
C     -------------------                                              *
C     DET: JACOBIEN                                                    *
C     J1: INVERSE DE LA MATRICE JACOBIENNE                             *
C     T1,T2: MATRICES DE TRANSFORMATION DES DERIVEES 2NDES             *
C                                                                      *
C     VARIABLES INTERNES:                                              *
C     ------------------                                               *
C     J: MATRICE JACOBIENNE                                            *
C     DJ: DERIVEE DE LA MATRICE JACOBIENNE                             *
C                                                                      *
C                                                                $     *
C     '''''''''''''''''DECLARATION DES VARIABLES''''''''''''''''''     *
C     VARIABLES:                                                       *
C                                                                      *
C                  ..................................... EN ENTREE     *
C                                                                      *
      REAL         X(*),Y(*),Z(*)
      INTEGER      NBNE
      DOUBLE PRECISION DTAU(2,NBNE),D2TAU(2,2,NBNE)
C                                                                      *
C                  ..................................... EN SORTIE     *
C                                                                      *
      DOUBLE PRECISION DET,J1(2,2),T1(2,2,2),T2(2,2,2,2)
C                                                                $     *
C                  ...................................... INTERNES     *
C                                                                      *
      DOUBLE PRECISION J(2,2),DJ(2,2,2)
      INTEGER      IA,IB,IG,ID,IK,IL,N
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
C     !24/12/91!  TATHI     !ADAPTATION MODULEF-PLAQUE EPAISSE   !     *
C                                                                      *
C                                                               $$     *
C                                                                      *
C***********************************************************************

C***********************************************************************
C                                                                      *
C     CORPS DU PROGRAMME:                                              *
C                                                                      *
C----------------------------------------------------------------------*
  
C     -----------------
C     CALCUL DE J ET DJ
C     -----------------
      CALL DINVEC(J,4)
      CALL DINVEC(DJ,8)
      DO 40 N= 1,NBNE
              DO 60 IA= 1,2
                  J(IA,1)= J(IA,1) + DTAU(IA,N)*X(N)
                  J(IA,2)= J(IA,2) + DTAU(IA,N)*Y(N)
                  DO 70 IB= 1,2
                      DJ(IA,IB,1)= DJ(IA,IB,1)
     &                            + D2TAU(IA,IB,N)*X(N)
                      DJ(IA,IB,2)= DJ(IA,IB,2)
     &                            + D2TAU(IA,IB,N)*Y(N)
 70               CONTINUE
 60           CONTINUE
 40   CONTINUE
  
C     -------------
C     CALCUL DE DET
C     -------------
      DET= J(1,1)*J(2,2) - J(1,2)*J(2,1)
  
C     ------------
C     CALCUL DE J1
C     ------------
      J1(1,1)= J(2,2)/DET
      J1(1,2)= -J(1,2)/DET
      J1(2,1)= -J(2,1)/DET
      J1(2,2)= J(1,1)/DET
  
C     ------------
C     CALCUL DE T2
C     ------------
      DO 80 IA=1,2
          DO 90 IB=1,2
              DO 100 IG=1,2
                  DO 110 ID=1,2
                      T2(IA,IB,IG,ID)= J1(IA,IG)*J1(IB,ID)
 110              CONTINUE
 100          CONTINUE
  90      CONTINUE 
  80  CONTINUE
  
C     ------------
C     CALCUL DE T1
C     ------------
      CALL DINVEC(T1,8)
      DO 120 IA=1,2
          DO 130 IB=1,2
              DO 140 ID=1,2
                  DO 150 IK=1,2
                      DO 160 IL=1,2
                          T1(IA,IB,IG)= T1(IA,IB,IG)
     &                           - 0.5D0*J1(IA,IK)*J1(IB,IL)*J1(ID,IG)
     &                             *(DJ(IK,ID,IL)+DJ(IL,ID,IK))
160                   CONTINUE
150               CONTINUE
140           CONTINUE
130       CONTINUE
120   CONTINUE
  
      RETURN
      END
