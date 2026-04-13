      FUNCTION VALEUR (D,XI)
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
C     PROJET:      MMC                                                 *
C                                                                $     *
C***********************************************************************
C***********************************************************************
C                                                                      *
C                                                                      *
C     BUT:   CALCULE LA VALEUR DE LA FONCTION REPRESENTEE PAR LA       *
C            MATRICE D, AU POINT XI                                    *
C                                                                $     *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     CONSTANTES:                                                      *
C                                                                      *
      INTEGER      NI, NJ
C                                                                      *
      PARAMETER    ( NI  = 5   ,
     &               NJ  = 5   )
C                                                                $     *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     VARIABLES:                                                       *
C                  ..................................... EN ENTREE     *
C                                                                      *
      DOUBLE PRECISION       D(0:NI,0:NJ)
C     LA MATRICE DE LA FONCTION
      DOUBLE PRECISION       XI(2)
C     LE POINT
C                                                                      *
C                  ..................................... EN SORTIE     *
C                                                                      *
      DOUBLE PRECISION       VALEUR
C                                                                $     *
C                  ...................................... INTERNES     *
C                                                                      *
      DOUBLE PRECISION       VI,VJ
      INTEGER      I,J
C     INDICES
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
C     !        !            !                                    !     *
C                                                                      *
C                                                               $$     *
C                                                                      *
C***********************************************************************
C***********************************************************************
C                                                                      *
C     CORPS DU PROGRAMME:                                              *
C                                                                      *
C                                                                      *
      VALEUR= 0.D0
      DO 10 I= 0,NI
          DO 20 J= 0,NJ
C     L'ORDI NE SAIT PAS CALCULER 0**0
              IF (XI(1).EQ. 0.D0 .AND. I.EQ.0) THEN
                  VI= 1.D0
              ELSE
                  VI= XI(1)**I
              END IF
              IF (XI(2).EQ. 0.D0 .AND. J.EQ.0) THEN
                  VJ= 1.D0
              ELSE
                  VJ= XI(2)**J
              END IF
              VALEUR= VALEUR + VI*VJ*D(I,J)
20        CONTINUE
10    CONTINUE
      RETURN
      END
