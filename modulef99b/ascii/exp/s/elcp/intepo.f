      SUBROUTINE INTEPO (NBNE,PHIMAT)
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
C     BUT: INITIALISATION DE LA MATRICE PHIMAT REPRESENTANT UNE        *
C          FONCTION D'INTERPOLATION DE TYPE LAGRANGE.                  *
C                                                                $     *
C***********************************************************************

C***********************************************************************
C                                                                      *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     CONSTANTES:                                                      *
C     ----------                                                       *
C     NDRI,NDRJ: DEGRE MAXIMUM EN KSI ET ETA DES POLYNOMES             *
C                D'INTERPOLATION,DOIVENT ETRE LES MEMES                *
C                DANS LES DIFFERENTS SOUS-PROGRAMMES.                  *
C                                                                      *
C     VARIABLE D'ENTREE:                                               *
C     -----------------                                                *
C     NBNE: NOMBRE DE NOEUDS PAR ELEMENT                               *
C                                                                      *
C     VARIABLE DE SORTIE:                                              *
C     -------------------                                              *
C     PHIMAT: MATRICE REPRESENTANT LES FONCTIONS D'INTERPOLATION       *
C                                                                      *
C     VARIABLE INTERNE:                                                *
C     ----------------                                                 *
C     T1,T2,T3,T4: MATRICES REPRESENTANT DES FONCTIONS INTERMEDIAIRES  *
C                                                                  $   *
C     ''''''''''''''''''''DECLARATION DES VARIABLES'''''''''''''''''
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
C                                                                      *
C                  ..................................... EN SORTIE     *
C                                                                      *
      REAL*8       PHIMAT(0:NDRI,0:NDRJ,NBNE)
C                                                                $     *
C                  ...................................... INTERNES     *
C                                                                      *
      INTEGER      NDR2
      DOUBLE PRECISION   T1(0:NDRI,0:NDRJ),T2(0:NDRI,0:NDRJ),
     &             T3(0:NDRI,0:NDRJ),T4(0:NDRI,0:NDRJ)
C                                                                      *
C                                                                $     *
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
C     !21/12/91! TATHI      !ADAPTATION MODULEF-PLAQUE EPAISSE   !     *
C                                                                      *
C                                                               $$     *
C                                                                      *
C***********************************************************************

C***********************************************************************
C                                                                      *
C     CORPS DU PROGRAMME:                                              *
C                                                                      *
C----------------------------------------------------------------------*

      NDR2= (NDRI+1)*(NDRJ+1)

      CALL DINVEC(PHIMAT,NDR2*NBNE)
  
      IF (NBNE.EQ.4) THEN
C             -------------
C             ... LINEAIRES
C             -------------
              PHIMAT(0,0,1)= 0.25D0
              PHIMAT(0,0,2)= 0.25D0
              PHIMAT(0,0,3)= 0.25D0
              PHIMAT(0,0,4)= 0.25D0
              PHIMAT(1,0,1)= -0.25D0
              PHIMAT(1,0,2)= 0.25D0
              PHIMAT(1,0,3)= 0.25D0
              PHIMAT(1,0,4)= -0.25D0
              PHIMAT(0,1,1)= -0.25D0
              PHIMAT(0,1,2)= -0.25D0
              PHIMAT(0,1,3)= 0.25D0
              PHIMAT(0,1,4)= 0.25D0
              PHIMAT(1,1,1)= 0.25D0
              PHIMAT(1,1,2)= -0.25D0
              PHIMAT(1,1,3)= 0.25D0
              PHIMAT(1,1,4)= -0.25D0

      ELSEIF (NBNE.EQ.8) THEN
C             ---------------------------
C             ... QUADRATIQUES INCOMPLETS
C             ---------------------------
C             CALCUL DES FONCTIONS INTERMEDIAIRES T1,T2,T3,T4
              CALL DINVEC (T1,NDR2)  
C ! T1= 1-KSI
              CALL DINVEC (T2,NDR2)   
C ! T2= 1-ETA
              CALL DINVEC (T3,NDR2)   
C ! T3= 1+KSI
              CALL DINVEC (T4,NDR2)   
C ! T4= 1+ETA
              T1(0,0)= 1.D0
              T1(1,0)= -1.D0
              T2(0,0)= 1.D0
              T2(0,1)= -1.D0
              T3(0,0)= 1.D0
              T3(1,0)= 1.D0
              T4(0,0)= 1.D0
              T4(0,1)= 1.D0
C             -----------------------------------------
              PHIMAT(0,0,1)= -0.25D0
              PHIMAT(1,0,1)= -0.25D0
              PHIMAT(0,1,1)= -0.25D0
              CALL MULT(PHIMAT(0,0,1),T1,PHIMAT(0,0,1))
              CALL MULT(PHIMAT(0,0,1),T2,PHIMAT(0,0,1))
C             -----------------------------------------
              PHIMAT(0,0,2)= -0.25D0
              PHIMAT(1,0,2)= 0.25D0
              PHIMAT(0,1,2)= -0.25D0
              CALL MULT(PHIMAT(0,0,2),T3,PHIMAT(0,0,2))
              CALL MULT(PHIMAT(0,0,2),T2,PHIMAT(0,0,2))
C             -----------------------------------------
              PHIMAT(0,0,3)= -0.25D0
              PHIMAT(1,0,3)= 0.25D0
              PHIMAT(0,1,3)= 0.25D0
              CALL MULT(PHIMAT(0,0,3),T3,PHIMAT(0,0,3))
              CALL MULT(PHIMAT(0,0,3),T4,PHIMAT(0,0,3))
C             -----------------------------------------
              PHIMAT(0,0,4)= -0.25D0
              PHIMAT(1,0,4)= -0.25D0
              PHIMAT(0,1,4)= 0.25D0
              CALL MULT(PHIMAT(0,0,4),T1,PHIMAT(0,0,4))
              CALL MULT(PHIMAT(0,0,4),T4,PHIMAT(0,0,4))
C             -----------------------------------------
              PHIMAT(0,0,5)= 0.5D0
              PHIMAT(2,0,5)= -0.5D0
              CALL MULT(PHIMAT(0,0,5),T2,PHIMAT(0,0,5))
C             -----------------------------------------
              PHIMAT(0,0,6)= 0.5D0
              PHIMAT(0,2,6)= -0.5D0
              CALL MULT(PHIMAT(0,0,6),T3,PHIMAT(0,0,6))
C             -----------------------------------------
              PHIMAT(0,0,7)= 0.5D0
              PHIMAT(2,0,7)= -0.5D0
              CALL MULT(PHIMAT(0,0,7),T4,PHIMAT(0,0,7))
C             -----------------------------------------
              PHIMAT(0,0,8)= 0.5D0
              PHIMAT(0,2,8)= -0.5D0
              CALL MULT(PHIMAT(0,0,8),T1,PHIMAT(0,0,8))
C             -----------------------------------------

      END IF
  
      RETURN
      END
