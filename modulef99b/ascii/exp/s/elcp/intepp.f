      SUBROUTINE INTEPP (NBNE,NBP,NBPN,PMAT)
C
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
C     BUT: INITIALISATION DES MATRICES PMAT REPRESENTANT LES           *
C          FONCTIONS D'INTERPOLATION P DE TYPE HERMITE, ET             *
C          INITIALISATION DU TABLEAU NBPN.                             *
C                                                                $     *
C***********************************************************************
C     UTILISATION:  NBPN PRECISE POUR CHAQUE NOEUD DE L'ELEMENT DE     *
C                   REFERENCE LE NOMBRE DE DDL EFFECTIVEMENT UTILISES  *
C                   POUR INTERPOLER U3. EN EFFET LES FONCTIONS         *
C                   D'HERMITE N'UTILISANT QUE LES NOEUDS SOMMETS DE    *
C                   L'ELEMENT,NOUS AVONS POUR LES NOEUDS SOMMETS       *
C                   (LES 1ERS NOEUDS) NBPN(N)= NBP, ET POUR LES        *
C                   NOEUDS INTERMEDIAIRES NBPN(N)= 0.                  *
C                                                                $     *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     CONSTANTES:                                                      *
C     ----------                                                       *
C     NDRI,NDRJ: DEGRE MAXIMUM EN KSI ET ETA DES POLYNOMES             *
C                D'INTERPOLATION,DOIVENT ETRE LES MEMES                *
C                DANS LES DIFFERENTS SOUS-PROGRAMMES.                  *
C                                                                      *
C     VARIABLES D'ENTREE:                                              *
C     -----------------                                                *
C     NBNE: NOMBRE DE NOEUDS PAR ELEMENT                               *
C     NBP:  NOMBRE DE DDL MAXIMUM PAR NOEUD                            *
C                                                                      *
C     VARIABLES DE SORTIE:                                             *
C     -------------------                                              *
C     NBPN: NOMBRE DE FONCTIONS P PAR NOEUD                            *
C     PMAT: MATRICE REPRESENTANT LES FONCTIONS D'INTERPOLATION         *
C                                                                      *
C                                                                $     *
C     ''''''''''''''DECLARATION DES VARIABLES'''''''''''''''''''''     *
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
      INTEGER      NBNE,NBP
C                                                                      *
C                  ..................................... EN SORTIE     *
C                                                                      *
      INTEGER      NBPN(NBNE)
      DOUBLE PRECISION  PMAT(0:NDRI,0:NDRJ,NBNE,NBP)
C                                                                $     *
C                  ...................................... INTERNES     *
C                                                                      *
      INTEGER      NDR2,N
      DOUBLE PRECISION  T1MAT(0:NDRI,0:NDRJ,4),
     &              TN(0:NDRI,0:NDRJ,4),TM(0:NDRI,0:NDRJ,4),EE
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
C     !20/12/91! TATHI      !ADAPTATION MODULEF-PLAQUE EPAISSE   !     *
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
      NDR2= (NDRI+1)*(NDRJ+1)
      CALL DINVEC(PMAT,NDR2*NBNE*NBP)
      CALL INVEC(NBPN,NBNE)
  
      IF (NBP.EQ.3) THEN
C             ----------------------
C             INITIALISATION DE NBPN
C             ----------------------
              DO N=1,4
                  NBPN(N)= 3
              END DO

C             ----- UTILISATION DE VARIABLES INTERMEDIAIRES -----
C             LEX VARIABLES A,B,C,D CORRESPONDENT AUX PHI1,2,3,4
              CALL INTEPO(4,T1MAT)
              EE= 0.5D0

C             ------------ NOEUD 1 ----------------------------
              PMAT(0,0,1,1)= 2.D0*EE
              PMAT(2,0,1,1)= -1.D0*EE
              PMAT(0,2,1,1)= -1.D0*EE
              PMAT(1,0,1,1)= -1.D0*EE
              PMAT(0,1,1,1)= -1.D0*EE
              CALL MULT(PMAT(0,0,1,1),T1MAT(0,0,1),PMAT(0,0,1,1))

              PMAT(0,0,1,2)= 1.D0*EE
              PMAT(2,0,1,2)= -1.D0*EE
              CALL MULT(PMAT(0,0,1,2),T1MAT(0,0,1),PMAT(0,0,1,2))

              PMAT(0,0,1,3)= 1.D0*EE
              PMAT(0,2,1,3)= -1.D0*EE
              CALL MULT(PMAT(0,0,1,3),T1MAT(0,0,1),PMAT(0,0,1,3))

C             ------------ NOEUD 2 ----------------------------
              PMAT(0,0,2,1)= 2.D0*EE
              PMAT(2,0,2,1)= -1.D0*EE
              PMAT(0,2,2,1)= -1.D0*EE
              PMAT(1,0,2,1)= 1.D0*EE
              PMAT(0,1,2,1)= -1.D0*EE
              CALL MULT(PMAT(0,0,2,1),T1MAT(0,0,2),PMAT(0,0,2,1))

              PMAT(0,0,2,2)= -1.D0*EE
              PMAT(2,0,2,2)= 1.D0*EE
              CALL MULT(PMAT(0,0,2,2),T1MAT(0,0,2),PMAT(0,0,2,2))

              PMAT(0,0,2,3)= 1.D0*EE
              PMAT(0,2,2,3)= -1.D0*EE
              CALL MULT(PMAT(0,0,2,3),T1MAT(0,0,2),PMAT(0,0,2,3))

C             ------------ NOEUD 3 ----------------------------
              PMAT(0,0,3,1)= 2.D0*EE
              PMAT(2,0,3,1)= -1.D0*EE
              PMAT(0,2,3,1)= -1.D0*EE
              PMAT(1,0,3,1)= 1.D0*EE
              PMAT(0,1,3,1)= 1.D0*EE
              CALL MULT(PMAT(0,0,3,1),T1MAT(0,0,3),PMAT(0,0,3,1))

              PMAT(0,0,3,2)= -1.D0*EE
              PMAT(2,0,3,2)= 1.D0*EE
              CALL MULT(PMAT(0,0,3,2),T1MAT(0,0,3),PMAT(0,0,3,2))

              PMAT(0,0,3,3)= -1.D0*EE
              PMAT(0,2,3,3)= 1.D0*EE
              CALL MULT(PMAT(0,0,3,3),T1MAT(0,0,3),PMAT(0,0,3,3))

C             ------------ NOEUD 4 ----------------------------
              PMAT(0,0,4,1)= 2.D0*EE
              PMAT(2,0,4,1)= -1.D0*EE
              PMAT(0,2,4,1)= -1.D0*EE
              PMAT(1,0,4,1)= -1.D0*EE
              PMAT(0,1,4,1)= 1.D0*EE
              CALL MULT(PMAT(0,0,4,1),T1MAT(0,0,4),PMAT(0,0,4,1))

              PMAT(0,0,4,2)= 1.D0*EE
              PMAT(2,0,4,2)= -1.D0*EE
              CALL MULT(PMAT(0,0,4,2),T1MAT(0,0,4),PMAT(0,0,4,2))

              PMAT(0,0,4,3)= -1.D0*EE
              PMAT(0,2,4,3)= 1.D0*EE
              CALL MULT(PMAT(0,0,4,3),T1MAT(0,0,4),PMAT(0,0,4,3))

      ELSE IF (NBP.EQ.4) THEN

C             ----------------------
C             INITIALISATION DE NBPN
C             ----------------------
              DO N=1,4
                  NBPN(N)= 4
              END DO

C             -------------- FONCTIONS INTERMEDIAIRES --------------
              CALL DINVEC(T1MAT,NDR2*2)
C             1+KSI
              T1MAT(0,0,1)= 1.D0    
              T1MAT(1,0,1)= 1.D0
C             1-KSI
              T1MAT(0,0,2)= 1.D0   
              T1MAT(1,0,2)= -1.D0
              CALL DINVEC(TN,NDR2*4)
              TN(0,0,1)= 0.5D0
              TN(1,0,1)= 0.25D0
              TN(0,0,2)= 0.25D0
              TN(1,0,2)= -0.25D0
              TN(0,0,3)= 0.5D0
              TN(1,0,3)= -0.25D0
              TN(0,0,4)= -0.25D0
              TN(1,0,4)= -0.25D0
              CALL MULT(TN(0,0,1),T1MAT(0,0,2),TN(0,0,1))
              CALL MULT(TN(0,0,1),T1MAT(0,0,2),TN(0,0,1))
              CALL MULT(TN(0,0,2),T1MAT(0,0,2),TN(0,0,2))
              CALL MULT(TN(0,0,2),T1MAT(0,0,1),TN(0,0,2))
              CALL MULT(TN(0,0,3),T1MAT(0,0,1),TN(0,0,3))
              CALL MULT(TN(0,0,3),T1MAT(0,0,1),TN(0,0,3))
              CALL MULT(TN(0,0,4),T1MAT(0,0,1),TN(0,0,4))
              CALL MULT(TN(0,0,4),T1MAT(0,0,2),TN(0,0,4))

              CALL DINVEC(T1MAT,NDR2*2)
C             1+ETA
              T1MAT(0,0,1)= 1.D0 
              T1MAT(0,1,1)= 1.D0
C             1-ETA
              T1MAT(0,0,2)= 1.D0
              T1MAT(0,1,2)= -1.D0
              CALL DINVEC(TM,NDR2*4)
              TM(0,0,1)= 0.5D0
              TM(0,1,1)= 0.25D0
              TM(0,0,2)= 0.25D0
              TM(0,1,2)= -0.25D0
              TM(0,0,3)= 0.5D0
              TM(0,1,3)= -0.25D0
              TM(0,0,4)= -0.25D0
              TM(0,1,4)= -0.25D0
              CALL MULT(TM(0,0,1),T1MAT(0,0,2),TM(0,0,1))
              CALL MULT(TM(0,0,1),T1MAT(0,0,2),TM(0,0,1))
              CALL MULT(TM(0,0,2),T1MAT(0,0,2),TM(0,0,2))
              CALL MULT(TM(0,0,2),T1MAT(0,0,1),TM(0,0,2))
              CALL MULT(TM(0,0,3),T1MAT(0,0,1),TM(0,0,3))
              CALL MULT(TM(0,0,3),T1MAT(0,0,1),TM(0,0,3))
              CALL MULT(TM(0,0,4),T1MAT(0,0,1),TM(0,0,4))
              CALL MULT(TM(0,0,4),T1MAT(0,0,2),TM(0,0,4))

C             ------------ NOEUD 1 ----------------------------
              CALL MULT(TN(0,0,1),TM(0,0,1),PMAT(0,0,1,1))
              CALL MULT(TN(0,0,2),TM(0,0,1),PMAT(0,0,1,2))
              CALL MULT(TN(0,0,1),TM(0,0,2),PMAT(0,0,1,3))
              CALL MULT(TN(0,0,2),TM(0,0,2),PMAT(0,0,1,4))

C             ------------ NOEUD 2 ----------------------------
              CALL MULT(TN(0,0,3),TM(0,0,1),PMAT(0,0,2,1))
              CALL MULT(TN(0,0,4),TM(0,0,1),PMAT(0,0,2,2))
              CALL MULT(TN(0,0,3),TM(0,0,2),PMAT(0,0,2,3))
              CALL MULT(TN(0,0,4),TM(0,0,2),PMAT(0,0,2,4))

C             ------------ NOEUD 3 ----------------------------
              CALL MULT(TN(0,0,3),TM(0,0,3),PMAT(0,0,3,1))
              CALL MULT(TN(0,0,4),TM(0,0,3),PMAT(0,0,3,2))
              CALL MULT(TN(0,0,3),TM(0,0,4),PMAT(0,0,3,3))
              CALL MULT(TN(0,0,4),TM(0,0,4),PMAT(0,0,3,4))

C             ------------ NOEUD 4 ----------------------------
              CALL MULT(TN(0,0,1),TM(0,0,3),PMAT(0,0,4,1))
              CALL MULT(TN(0,0,2),TM(0,0,3),PMAT(0,0,4,2))
              CALL MULT(TN(0,0,1),TM(0,0,4),PMAT(0,0,4,3))
              CALL MULT(TN(0,0,2),TM(0,0,4),PMAT(0,0,4,4))

      ENDIF   
              
      RETURN
      END
