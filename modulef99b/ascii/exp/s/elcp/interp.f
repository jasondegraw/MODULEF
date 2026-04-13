      SUBROUTINE INTERP(NBNE,NBP,
     &                  PHIMAT,DFIMAT,PMAT,D1PMAT,D2PMAT,LMAT)
C***********************************************************************
C     LABORATOIRE DE PRODUCTIQUE                  TEL 97.05.94.11      *
C     CENTRE DE GENIE INDUSTRIEL                                       *
C     56520        GUIDEL-PLAGES                                       *
C***********************************************************************
C                                                                      *
C     TITRE:  INTERPOL                                                 *
C                                                                      *
C     DATE:   08/06/90                                                 *
C                                                                      *
C     AUTEUR: J-P HILY                                                 *
C                                                                      *
C     BUT:    CHOIX DES FONCTIONS D'INTERPOLATION ET CALCUL DES        *
C             DERIVEES                                                 *
C                                                                      *
C     MODIFICATIONS:                                                   *
C     ____________________________________________________________     *
C     ! DATE  !  AUTEUR   !   BUT                                !     *
C     ------------------------------------------------------------     *
C     !       !           !                                      !     *
C     !       !           !                                      !     *
C                                                                      *
C***********************************************************************
C ---------------- DECLARATIONS DES VARIABLES --------------------------
      INTEGER     MAXII,MAXJ
      PARAMETER   (MAXII=5, MAXJ=5)
C     '''''''''''''''''''''''''''''''''''''' PARAMETRES D'ENTREE '''''''
      INTEGER     NBNE,NBP
C     '''''''''''''''''''''''''''''''''''''' PARAMETRES DE SORTIE ''''''
      DOUBLE PRECISION      PHIMAT(0:MAXII,0:MAXJ,NBNE),
     &            DFIMAT(0:MAXII,0:MAXJ,2,NBNE),
     &            PMAT(0:MAXII,0:MAXJ,NBNE,NBP),
     &            D1PMAT(0:MAXII,0:MAXJ,2,NBNE,NBP),
     &            D2PMAT(0:MAXII,0:MAXJ,2,2,NBNE,NBP),
     &            LMAT(0:MAXII,0:MAXJ,NBNE)
C     ''''''''''''''''''''''''''''''''''''' VARIABLES INTERNES '''''''''
      INTEGER     NDIM
      INTEGER     N,NP
      DOUBLE PRECISION      EE
C ---------------- EXECUTION -------------------------------------------
      NDIM= (MAXII+1)*(MAXJ+1)
C         -------------------
C         CAS DES QUADRANGLES
C         -------------------
C         -----------------------
C         CHOIX DES FONCTIONS PHI
C         -----------------------
          CALL DINVEC(PHIMAT,NDIM*NBNE)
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
C         ---------------------
C         CHOIX DES FONCTIONS P
C         ---------------------
          CALL DINVEC(PMAT,NDIM*NBNE*NBP)
C             ----- UTILISATION DE VARIABLES INTERMEDIAIRES -----
C             LES VARIABLES A,B,C,D CORRESPONDENT AUX PHI1,2,3,4
              EE= 0.5D0
C             ------------ NOEUD 1 ----------------------------
              PMAT(0,0,1,1)= 2.D0*EE
              PMAT(2,0,1,1)= -1.D0*EE
              PMAT(0,2,1,1)= -1.D0*EE
              PMAT(1,0,1,1)= -1.D0*EE
              PMAT(0,1,1,1)= -1.D0*EE
              CALL MULT(PMAT(0,0,1,1),PHIMAT(0,0,1),PMAT(0,0,1,1))
              PMAT(0,0,1,2)= 1.D0*EE
              PMAT(2,0,1,2)= -1.D0*EE
              CALL MULT(PMAT(0,0,1,2),PHIMAT(0,0,1),PMAT(0,0,1,2))
              PMAT(0,0,1,3)= 1.D0*EE
              PMAT(0,2,1,3)= -1.D0*EE
              CALL MULT(PMAT(0,0,1,3),PHIMAT(0,0,1),PMAT(0,0,1,3))
C             ------------ NOEUD 2 ----------------------------
              PMAT(0,0,2,1)= 2.D0*EE
              PMAT(2,0,2,1)= -1.D0*EE
              PMAT(0,2,2,1)= -1.D0*EE
              PMAT(1,0,2,1)= 1.D0*EE
              PMAT(0,1,2,1)= -1.D0*EE
              CALL MULT(PMAT(0,0,2,1),PHIMAT(0,0,2),PMAT(0,0,2,1))
              PMAT(0,0,2,2)= -1.D0*EE
              PMAT(2,0,2,2)= 1.D0*EE
              CALL MULT(PMAT(0,0,2,2),PHIMAT(0,0,2),PMAT(0,0,2,2))
              PMAT(0,0,2,3)= 1.D0*EE
              PMAT(0,2,2,3)= -1.D0*EE
              CALL MULT(PMAT(0,0,2,3),PHIMAT(0,0,2),PMAT(0,0,2,3))
C             ------------ NOEUD 3 ----------------------------
              PMAT(0,0,3,1)= 2.D0*EE
              PMAT(2,0,3,1)= -1.D0*EE
              PMAT(0,2,3,1)= -1.D0*EE
              PMAT(1,0,3,1)= 1.D0*EE
              PMAT(0,1,3,1)= 1.D0*EE
              CALL MULT(PMAT(0,0,3,1),PHIMAT(0,0,3),PMAT(0,0,3,1))
              PMAT(0,0,3,2)= -1.D0*EE
              PMAT(2,0,3,2)= 1.D0*EE
              CALL MULT(PMAT(0,0,3,2),PHIMAT(0,0,3),PMAT(0,0,3,2))
              PMAT(0,0,3,3)= -1.D0*EE
              PMAT(0,2,3,3)= 1.D0*EE
              CALL MULT(PMAT(0,0,3,3),PHIMAT(0,0,3),PMAT(0,0,3,3))
C             ------------ NOEUD 4 ----------------------------
              PMAT(0,0,4,1)= 2.D0*EE
              PMAT(2,0,4,1)= -1.D0*EE
              PMAT(0,2,4,1)= -1.D0*EE
              PMAT(1,0,4,1)= -1.D0*EE
              PMAT(0,1,4,1)= 1.D0*EE
              CALL MULT(PMAT(0,0,4,1),PHIMAT(0,0,4),PMAT(0,0,4,1))
              PMAT(0,0,4,2)= 1.D0*EE
              PMAT(2,0,4,2)= -1.D0*EE
              CALL MULT(PMAT(0,0,4,2),PHIMAT(0,0,4),PMAT(0,0,4,2))
              PMAT(0,0,4,3)= -1.D0*EE
              PMAT(0,2,4,3)= 1.D0*EE
              CALL MULT(PMAT(0,0,4,3),PHIMAT(0,0,4),PMAT(0,0,4,3))
C     ---------------------
C     CHOIX DES FONCTIONS L
C     ---------------------
      CALL VECVEC(PHIMAT,LMAT,NDIM*NBNE)
C     -------------------
C     CALCUL DES DERIVEES
C     -------------------
      DO 10 N= 1,NBNE
          CALL DERIVE(PHIMAT(0,0,N),DFIMAT(0,0,1,N))
          DO 20 NP= 1,NBP
              CALL DERIVE(PMAT(0,0,N,NP),D1PMAT(0,0,1,N,NP))
              CALL DERIVE(D1PMAT(0,0,1,N,NP),D2PMAT(0,0,1,1,N,NP))
              CALL DERIVE(D1PMAT(0,0,2,N,NP),D2PMAT(0,0,1,2,N,NP))
20        CONTINUE
10    CONTINUE
      RETURN
      END
