      SUBROUTINE PTINT (NBI,XI,PI)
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
C     BUT:         INITIALISATION DES COORDONNEES DES POINTS          *
C                  D'INTEGRATION ET DES POIDS CORESPONDANTS.          *
C                                                                $     *
C***********************************************************************
C***********************************************************************
C                                                                      *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     VARIABLE D'ENTREE:                                               *
C     -----------------                                                *
C     NBI: NOMBRE DE POINTS D'INTEGRATION                              *
C                                                                      *
C     VARIABLES DE SORTIE:                                             *
C     -------------------                                              *
C     XI: COORDONNEES DES POINTS D'INTEGRATION                         *
C     PI: POIDS                                                        *
C                                                                $     *
C     ''''''''''''''DECLARATION DES VARIABLES'''''''''''''''''''''     *
C                                                                      *
C     VARIABLES:                                                       *
C                                                                      *
C                  ..................................... EN ENTREE     *
C                                                                      *
      INTEGER     NBI    
C                                                                $     *
C                  ..................................... EN SORTIE     *
C                                                                      *
       DOUBLE PRECISION XI(2,NBI),PI(NBI) 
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

C     ------------------------------
C     CHOIX DES POINTS D'INTEGRATION
C     POUR LES ELEMENTS 
C     ------------------------------

              XI(1,1)= 1.D0/DSQRT(3.D0)
              XI(2,1)= 1.D0/DSQRT(3.D0)
              XI(1,2)= 1.D0/DSQRT(3.D0)
              XI(2,2)= -1.D0/DSQRT(3.D0)
              XI(1,3)= -1.D0/DSQRT(3.D0)
              XI(2,3)= 1.D0/DSQRT(3.D0)
              XI(1,4)= -1.D0/DSQRT(3.D0)
              XI(2,4)= -1.D0/DSQRT(3.D0)

              PI(1)= 1.D0
              PI(2)= 1.D0
              PI(3)= 1.D0
              PI(4)= 1.D0


      RETURN
      END
