      SUBROUTINE MULT (D1,D2,D3)
C                                                                $     *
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
C     BUT:   D1 ET D2 ETANT LES MATRICES REPRESENTANT LES FONCTIONS    *
C            POLYNOMIALES F1(XI,ETA) ET F2(XI,ETA) RESPECTIVEMENT,     *
C            CALCULE D3 LA MATRICE REPRESENTANT LA FONCTION F3,        *
C            F3(XI,ETA)= F1(XI,ETA)*F2(XI,ETA).                        *
C                                                                $     *
C***********************************************************************
C***********************************************************************
C                                                                      *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     UTILISATION:  L'ALGORITHME PERMET L'UTILISATION DES MEMES        *
C            VARIABLES EN ENTREE ET EN SORTIE                          *
C                                                                $     *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     CONSTANTES:                                                      *
C     ----------                                                       *
C     NDRI,NDRJ: DEGRE MAXIMUM EN KSI ET ETA DES POLYNOMES             *
C                D'INTERPOLATION DOIVENT ETRE LES MEME DANS LES        *
C                DIFFERENTS SOUS-PROGRAMMES                            *
C                                                                      *
C     VARIABLES D'ENTREE:                                              *
C     ------------------                                               *
C     D1,D2: MATRICES A MULTIPIER                                      *
C                                                                      *
C     VARIABLE DE SORTIE:                                              *
C     ------------------                                               *
C     D3: LE RESULTAT                                                  *
C                                                                      *
C     VARIABLE INTERNE:                                                *
C     ----------------                                                 *
C     D4: LE RESULTAT AFIN DE CONSERVER LES DONNEES LORSQUE D3=D1      *
C         OU D3=D2                                                     *
C                                                                $     *
C     ''''''''''''''''DECLARATION DES VARIABLES'''''''''''''''''''     *
C     CONSTANTES:                                                      *
C                                                                      *
      INTEGER     NDRI,NDRJ 
      PARAMETER   (NDRI=5, NDRJ=5)
C                                                                $     *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     VARIABLES:                                                       *
C                  ..................................... EN ENTREE     *
C                                                                      *
      DOUBLE PRECISION  D1(0:NDRI,0:NDRJ),D2(0:NDRI,0:NDRJ)
C                                                                      *
C                  ..................................... EN SORTIE     *
C                                                                      *
      DOUBLE PRECISION  D3(0:NDRI,0:NDRJ)  
C                                                                $     *
C                  ...................................... INTERNES     *
C                                                                      *
      DOUBLE PRECISION  D4(0:NDRI,0:NDRJ) 
      INTEGER      I1,J1,I2,J2  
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
C     !23/12/91!  TATHI     ! ADAPTATION MODULEF-PLAQUE EPAISSE  !     *
C     !        !            !                                    !     *
C                                                               $$     *
C                                                                      *
C***********************************************************************
  
C***********************************************************************
C                                                                      *
C     CORPS DU PROGRAMME:                                              *
C                                                                      *
C----------------------------------------------------------------------*

      CALL DINVEC(D4,(NDRI+1)*(NDRJ+1))
  
      DO I1= 0,NDRI
          DO J1= 0,NDRJ
              DO I2= 0,NDRI
                  DO J2= 0,NDRJ 
                    IF (((I1+I2).LE.NDRI).AND.((J1+J2).LE.NDRJ)) THEN
                          D4(I1+I2,J1+J2)= D4(I1+I2,J1+J2)
     &                                +D1(I1,J1)*D2(I2,J2)  
                    END IF
                  END DO
              END DO
          END DO
      END DO
  
      CALL VECVEC(D4,D3,(NDRI+1)*(NDRJ+1))
  
      RETURN
      END
