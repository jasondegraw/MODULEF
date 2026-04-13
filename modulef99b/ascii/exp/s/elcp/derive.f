      SUBROUTINE DERIVE (D1,D2)
C                                                                      *
C***********************************************************************
C     UNIVERSITE DE BRETAGNE OCCIDENTALE   ---   I.U.T. DE LORIENT     *
C***********************************************************************
C     LABORATOIRE DE PRODUCTIQUE        CENTRE DE GENIE INDUSTRIEL     *
C          TEL 97.05.94.11              56520        GUIDEL-PLAGES     *
C***********************************************************************
  
C***********************************************************************
C                                                                      *
C     DATE:        20/03/90                                            *
C                                                                $     *
C     AUTEUR:      J-P HILY                                            *
C                                                                $     *
C     BUT:   CALCULE LA MATRICE D2 REPRESENTANT LA DERIVEE DE          *
C            LA FONCTION REPRESENTEE PAR LA MATRICE D1.                *
C                                                                $     *
C***********************************************************************
  
C***********************************************************************
C                                                                      *
C                                                                $     *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     CONSTANTES:                                                      *
C     ----------                                                       *
C     NDRI,NDRJ: DEGRE MAXIMUM EN KSI ET ETA DES POLYNOMES             *
C                D'INTERPOLATION,DOIVENT ETRE LES MEMES                *
C                DANS LES DIFFERENTS SOUS-PROGRAMMES.                  *
C                                                                      *
C     VARIABLE D'ENTREE:                                               *
C     -----------------                                                *
C     D1: MATRICE A DERIVER                                            *
C     D2: LES DERIVEES PAR RAPPORT A CHACUNE DES COORDONNEES           *
C                                                                $     *
C     ''''''''''''''DECLARATION DES VARIABLES'''''''''''''''''''''     *
C     CONSTANTES:                                                      *
C                                                                      *
      INTEGER     NDRI,NDRJ 
      PARAMETER   (NDRI=5, NDRJ=5)
C                                                                $     *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     VARIABLES:                                                       *
C                  ..................................... EN ENTREE     *
C                                                                      *
      DOUBLE PRECISION D1(0:NDRI,0:NDRJ)
C                                                                      *
C                  ..................................... EN SORTIE     *
C                                                                      *
      DOUBLE PRECISION D2(0:NDRI,0:NDRJ,2)
C                                                                $     *
C                  ...................................... INTERNES     *
C                                                                      *
      INTEGER      I,J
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
C     !23/12/91!  TATHI     !ADAPTATION MODULEF_PLAQUE EPAISSE   !     *
C     !        !            !                                    !     *
C                                                               $$     *
C                                                                      *
C***********************************************************************
  
C***********************************************************************
C                                                                      *
C     CORPS DU PROGRAMME:                                              *
C                                                                      *
C----------------------------------------------------------------------*

      DO J= 0,NDRJ
          DO I= 1,NDRI
              D2(I-1,J,1)= I*D1(I,J)
          END DO
          D2(NDRI,J,1)= 0.D0
      END DO
  
      DO I= 0,NDRI
          DO J= 1,NDRJ
              D2(I,J-1,2)= J*D1(I,J)
          END DO
          D2(I,NDRJ,2)= 0.D0
      END DO
  
      RETURN
      END
