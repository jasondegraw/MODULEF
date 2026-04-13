      SUBROUTINE   CONPOR(VOL,MOTEL,ELAS,E,E3)
C                                                                      *
C***********************************************************************
C     UNIVERSITE DE BRETAGNE OCCIDENTALE   ---   I.U.T. DE LORIENT     *
C***********************************************************************
C           LABORATOIRE DE GENIE MECANIQUE ET PRODUCTIQUE              *
C                        TEL 97.05.94.11                               *
C          CENTRE DE GENIE INDUSTRIEL  56520 GUIDEL-PLAGES             *
C***********************************************************************
C***********************************************************************
C                                                                      *
C     DATE:        25/02/90                                            *
C                                                                $     *
C     AUTEUR:      G-RIO/B-TATHI                                       *
C                                                                $     *
C     PROJET:      ELEMENT FINI PLAQUE EPAISSE - MODULEF               *
C                                                                $     *
C***********************************************************************
C***********************************************************************
C                                                                $     *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     BUT: RECOPIE DE LA LOI DE COMPORTEMENT DANS DES TABLEAUX         *
C                                                                $     *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     VARIABLES:                                                       *
C                                                                      *
C                  ..................................... EN ENTREE     *
C     TABLEAU MODULEF                                                  *
      DOUBLE PRECISION     ELAS(6,6),VOL(*)
      INTEGER    MOTEL
C                                                                      *
C                  ..................................... EN SORTIE     *
C     TABLEAUX PLAQUE EPAISSE                                          *
      DOUBLE PRECISION     E(2,2,2,2),E3(2,2)
C
C                  ..................................... EN INTERNE    *
C                                                                      *
      DOUBLE PRECISION     M11,M12,M13,M22,M23,M33,DET
C                                                                      *
C***********************************************************************
C***********************************************************************
C                                                                      *
C     VERIFICATION:                                                    *
C                                                                $     *
C     ''''''''''''''''''''''''''''''''''''''''''''''''''''''''''''     *
C     MODIFICATIONS:                                                   *
C                                                                      *
C     !  DATE  !   AUTEUR   !       BUT                          !     *
C     ------------------------------------------------------------     *
C                                                               $$     *
C                                                                      *
C***********************************************************************
C***********************************************************************
C                                                                      *
C     CORPS DU PROGRAMME:                                              *
C                                                                      *
C                                                                      *
       CALL DINVEC(E,16)
       CALL DINVEC(E3,4)
       IF (MOTEL.EQ.1) THEN
C    ..... CAS ISOTROPE
          CALL E73ELA(VOL,MOTEL,ELAS)
          E(1,1,1,1) = ELAS(1,1)
          E(1,1,2,2) = ELAS(1,2)
          E(2,2,2,2) = ELAS(2,2)
          E(1,2,1,2) = ELAS(4,4)
          E3(1,1) = ELAS(6,6)
          E3(2,2) = ELAS(5,5)
       ELSE
C    ..... CAS ORTHOTROPE
C        -------------------------------------------
C        INVERSION DE LA MATRICE DE SOUPLESSE
C        -------------------------------------------
          M11 = 1./VOL(1)
          M12 = -VOL(4)/VOL(1)
          M13 = -VOL(5)/VOL(1)
          M22 = 1./VOL(2)
          M23 = -VOL(6)/VOL(2)
          M33 = 1./VOL(3)
C         ---------------------
C         CALCUL DU DETERMINANT
C         ---------------------
          DET= M11 *(M22*M33 - M23**2) + M12 *(M13*M23 - M12*M33)
     &                                 + M13 *(M12*M23 - M13*M22)
C         -----------
C         CALCUL DE A
C         -----------
C         LES TERMES DE A SONT LES TERMES DE LA MATRICE INVERSE DE M
          E(1,1,1,1)= (M22*M33 - M23**2) / DET
          E(2,2,2,2)= (M11*M33 - M13**2) / DET
          E(1,1,2,2)= (M13*M23 - M12*M33) / DET
          E(2,2,1,1)=E(1,1,2,2)
          E(2,2,2,2)= (M11*M22 - M12**2) / DET
          E(1,2,1,2)= VOL(7)
          E(1,2,2,1)= E(1,2,1,2)
          E(2,1,2,1)= E(1,2,1,2)
          E(2,1,1,2)= E(1,2,1,2)
          E3(1,1)= VOL(8)
          E3(2,2)= VOL(9)
       END IF
       END
