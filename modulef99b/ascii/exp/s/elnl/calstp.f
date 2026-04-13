      SUBROUTINE CALSTP(NE,NOE,NNOD,NPOIN,NGAUSS,NCLRL,NDIM,RR,E1,NDSD,
     +           NOSUB,NFAUX,LATER,IBDC5,DBDC6,NU,DETC,PHI,U,GAUX,ZAUX,
     +           POID,FGRAD,DJ0,ERROR,TOL1,ITERGC,PENAL,R2AUX,R3AUX
     +           ,RO,ICODE,MAT4G,MAT5G,DMAT6G,DERID1,IEAXI)
C ---------------------------------------------------------------
C    COMPUTATION BY A NEWTON ALGORITHM OF THE STEP RO          I
C    IN A CONJUGATE GRADIENT ALGORITHN IN FINITE ELASTICITY    I
C    CONTACT CONDITION ARE INMPOSED ON THE DISPLACEMENTS       I
C    AND ARE TREATED BY PENALISATION.                          I
C                                                              I
C    THIS SUBROUTINE IS CALLED BY RESOLU                       I
C ---------------------------------------------------------------
C    PROGRAMMEUR: PATRICK LE TALLEC   M.R.C. MADISON (U.S.A.)
C ---------------------------------------------------------------
C   INPUT :
C   -----
C     NE        INT        NUMBER OF FINITE ELEMENTS
C     NOE       INT        NUMBER OF NODES
C     NDIM      INT        NUMBER OF DEGREES OF FREEDOM BY NODES
C     NNOD      INT        NUMBER OF NODES PER ELEMENT
C     NPOIN     INT        NUMBER OF INTEGRATION POINTS FOR THE
C                          INCOMPRESSIBILITY TERMS  PER ELEMENT
C     NGAUSS    INT        NUMBER OF INTEG. POINTS FOR THE STIFFNESS
C     NCLRL     INT        NUMBER OF CONTACT LINEAR CONSTRAINTS
C     PENAL     REAL       PENALTY COEFFICIENT FOR THE CONTACT
C     RR        REAL       REGULARIZATION COEFFICIENT
C     E1        REAL       FIRST MOONEY RIVLIN COEFFICIENT
C     NFAUX     INT        NUMBER OF THE FILE WHERE THE GRADIENT OF
C                          THE SHAPE FUNCTIONS IS STORED
C     IBDC5(1)  INT        NUMBER OF DOF ON CONTACT
C     DBDC6(1)  REAL       COEFFICIENTS OF THE LINEAR RELATIONS OF
C                          CONTACT
C     LATER     LOGICAL    LATER(NCLRL) .TRUE. MEANS UNILATERAL CONTACT
C     NU        INT        NU(NNOD,NE)   NUMBER OF THE NODES OF
C                          EACH ELEMENT
C     DETC      REAL       DETC(NPOIN,NE)  VOLUME OF EACH ELEMENT
C     PHI       REAL       PHI(NPOIN,NNOD,I,NE)  GRADIENT OF THE BASIS
C                          FUNCTIONS AT THE CENTER OF EACH ELEMENT IN
C                          THE DIRECTION I(I=1,2,3)
C     ZAUX(1)   REAL       DESCENT DIRECTION
C     GAUX(1)   REAL       GRADIENT  DIRECTION
C     DJ0       REAL       SCALAR PRODUCT GAUX.ZAUX
C     ERROR     REAL       RESIDU ASSOCIATED TO U,V,W
C     TOL       REAL       REQUIRED PRECISION
C     ITERGC    INT        NUMBER OF THE CONSIDERED ITERATION
C     PENAL     REAL       PENALTY COEFFICIENT
C     POID      REAL       POID(NGAUSS) WEIGHT OF THE GAUSS POINTS
C     FGRAD     REAL       FGRAD(NGAUSS,NNOD,NDIM)  GRADIENT OF THE
C                          SHAPE FUNCTIONS
C                          N.B: POID AND FGRAD ARE READ ON NFAUX
C  OUTPUT :
C  --------
C     RO        REAL       DESCENT STEP
C  AUXILIARY VARIABLES :
C  --------------------
C     R2AUX,R3AUX
C ...................................................................
      EXTERNAL DERID1
       DIMENSION NU(NNOD,NE),LATER(*),IBDC5(*),DBDC6(*),
     +           DETC(NPOIN,NE),PHI(NPOIN,NNOD,NDIM,NE),
     +           POID(NGAUSS),FGRAD(NGAUSS,NNOD,NDIM),NDT(3),
     +           U(NOE,NDIM),R2AUX(NOE,NDIM),R3AUX(NOE,NDIM),
     +           GAUX(NOE,NDIM),ZAUX(NOE,NDIM),FFU(3,3),FFZ(3,3),
     +           MAT5G(*),MAT4G(*),DMAT6G(*),E1(NDSD),NOSUB(NE)
       DOUBLE PRECISION RR,E1,DBDC6,DETC,FFU,FFZ,DUU,DERID1,
     +                  R2AUX,R3AUX,GAUX,ZAUX,U,RO,DJ0,ERROR,
     +                  AJ1,AJ0,EPSA,FXX,DFX,PENAL,TOL,TOL1,TAEK,TAEJ
     +                  ,FGRAD,POID,PHI,DMAT6G,CTES
      LOGICAL LATER
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      COMMON/COMPOR/LOI,NBRCT,NDSDT,NDSDE,CTES(100)
      TOL = -TOL1*1.D-5
      NDINC=NDIM
      IF(IEAXI.EQ.1)NDINC=2
C
C     TEST ON THE DESCENT DIRECTION
C     -----------------------------------
      IF (DJ0 .GE. TOL) THEN
         DO 1 I = 1,NOE
         DO 1 J = 1,NDINC
    1       ZAUX(I,J) = GAUX(I,J)
         DJ0 = -ERROR
      END IF
      TOL=ABS(DJ0)*MAX(1.D-10,SQRT(TOL1))
C
C     COMPUTE ZAUX*A*ZAUX
C     ---------------------
      AJ1 = 0.D0
             IF (IEAXI.EQ.0) THEN
      J1  = 1
      DO 2 I=1,NOE
           J2=MAT4G(I+1) - 1
           IF(J1.GT.J2) GO TO 24
           DO 21 J=J1,J2
              NOCOL = MAT5G(J)
              DO 22 K = 1 , NDIM
                  AJ1 = AJ1 + ZAUX(NOCOL,K)*ZAUX(I,K)*
     +                   DMAT6G(J)*2
   22         CONTINUE
   21      CONTINUE
C
C           LE COEFFICIENT DIAGONAL
C
   24       J2 = J2 + 1
            DO 23 K = 1 , NDIM
                AJ1 = AJ1 + ZAUX(I,K)**2*DMAT6G(J2)
   23       CONTINUE
            J1 = J2 + 1
    2       CONTINUE
                  ELSE
      NDT(1)=0
      NDT(2)=MAT4G(NOE+1)
      NDT(3)=0
      J1=1
      DO 8 I=1,NOE
           J2=MAT4G(I+1) - 1
           IF(J1.LE.J2) THEN
                DO 80 J=J1,J2
                     NOCOL=MAT5G(J)
                     DO 800 K=1,NDINC
  800                AJ1=AJ1+2.*ZAUX(NOCOL,K)*ZAUX(I,K)
     +                      *DMAT6G(J+NDT(K))
   80           CONTINUE
           END IF
           J2=J2+1
           DO 81 K=1,NDINC
   81      AJ1=AJ1+ZAUX(I,K)**2*DMAT6G(J2+NDT(K))
           J1=J2+1
    8 CONTINUE
                      END IF
C
C            AJOUTER LES TERMES D'ENERGIE DE DERID1C
C            =======================================
C
      IF( ICODE .EQ. 3) THEN
        REWIND NFAUX
        READ(NFAUX)
C
        DO 3 L = 1,NE
            NDSDE = NOSUB(L)
C           READ THE ARRAYS TAE5 AND TAE6
C
            READ(NFAUX) LE,L1,(POID(I),I = 1,L1)
            READ(NFAUX) LE,L1,(((FGRAD(K,I,J),K = 1,NGAUSS),
     +                  I = 1,NNOD),J=1,NDIM)
C
C           LOOP ON THE DISPLACEMENTS GAUSS POINTS
            DO 30 K = 1,NGAUSS
               TAEK  =  POID(K)
               DO 300 I = 1,NDIM
                  DO 303 J = 1,NDIM
                      FFU(I,J) = 0.0
                      FFZ(I,J) = 0.0
  303             CONTINUE
                  FFU(I,I) = 1.
  300          CONTINUE
               DO 301 NP = 1,NNOD
                  NNP = NU(NP,L)
                  DO 3010 J = 1,NDIM
                     TAEJ     = FGRAD(K,NP,J)
                     DO 3010 I = 1,NDIM
                        FFU(I,J) = FFU(I,J)+U(NNP,I)*TAEJ
                        FFZ(I,J) = FFZ(I,J)+ZAUX(NNP,I)*TAEJ
 3010             CONTINUE
  301          CONTINUE
               DUU = DERID1(2,I,J,FFU,FFZ,E1(NDSDE),NDIM)
               AJ1 = AJ1+DUU*TAEK
   30       CONTINUE
    3 CONTINUE
      ELSE IF( ICODE .EQ. 2) THEN
C
C        LOOP ON THE PRESSURE GAUSS POINTS
C
         DO 5 L = 1,NE
            NDSDE = NOSUB(L)
            DO 31 K = 1,NPOIN
               TAEK = DETC(K,L)
               DO 3101 I = 1,NDIM
               DO 310 J = 1,NDIM
                    FFU(I,J) = 0.
  310               FFZ(I,J) = 0.
               FFU(I,I) =1.
 3101          CONTINUE
            DO 311 NP = 1,NNOD
               NNP = NU(NP,L)
               DO 3110 NDI = 1,NDIM
               TAEJ = PHI(K,NP,NDI,L)
               DO 3110 I = 1,NDIM
                    FFZ(I,NDI) = FFZ(I,NDI)+ZAUX(NNP,I)*TAEJ
                    FFU(I,NDI) = FFU(I,NDI)+U(NNP,I)*TAEJ
 3110          CONTINUE
  311       CONTINUE
            DUU = DERID1(2,I,NDI,FFU,FFZ,E1(NDSDE),NDIM)
            AJ1 = AJ1+DUU*TAEK
   31    CONTINUE
    5   CONTINUE
      END IF
C
C     COMPUTE OF GRAD(PHI(L))*ZAUX
C     ---------------------------
      MODE = 0
      CALL EVALUJ(NDIM,NOE,ZAUX,NCLRL,
     +            IBDC5,DBDC6,LATER,R3AUX(1,2),MODE)
C
          NLATER=0
          DO 51 I=1,NCLRL
          IF(LATER(I)) THEN
          NLATER=NLATER+1
          ELSE
          AJ1= AJ1 + PENAL* R3AUX(I,2)**2
          ENDIF
   51     CONTINUE
C
C     ------------------------
C     - ITERATIONS OF NEWTON -
C     ------------------------
      IF(NLATER.EQ.0) THEN
         RO = MIN(-DJ0/AJ1,10.D0)
         RETURN
       END IF
       NMAX = 15
       RO   = 0.D0
       DO 4 ITER = 1,NMAX
C
C         COMPUTE GRADIENT OF J(U-R0*ZAUX)
C         --------------------------------
C         CALCUL PART RELATED TO PENALISATION
          DO 40 I = 1,NOE
          DO 40 J = 1,NDINC
             R2AUX(I,J)     = U(I,J)-RO*ZAUX(I,J)
   40     CONTINUE
          MODE = 1
          CALL EVALUJ(NDIM,NOE,R2AUX,NCLRL,IBDC5,DBDC6,LATER,
     +                R3AUX,MODE)
C         ADD THIS TO MATRICIAL PART
          FXX = RO*AJ1+DJ0
          DO 41 L = 1,NCLRL
      IF(LATER(L))FXX= FXX-PENAL*R3AUX(L,1)**2*R3AUX(L,2)
   41     CONTINUE
C         SUBSTRACT THE PENALISATION TERM AT RO  = 0
C         WHICH IS IN DJ0
          IF (ITER .EQ. 1) AJ3 = FXX-DJ0
          FXX = FXX-AJ3
C
C         TEST ON FXX,COMPUTE DERIVATIVE AND UPDATING
C         -------------------------------------------
          IF (DABS(FXX) .LT. TOL .AND. ITER .GT. 1) RETURN
          IF (DABS(FXX) .LT. 1.D-30) RETURN
          DFX = AJ1
          DO 42 L = 1,NCLRL
          IF(LATER(L)) DFX = DFX +2.*PENAL*R3AUX(L,1)*R3AUX(L,2)**2
   42     CONTINUE
          RO = RO-FXX/DFX
          IF (RO .LT. 10.D0) GO TO 4
          RO = 10.D0
          RETURN
    4 CONTINUE
C
C     END NEWTON
C
      WRITE(IMPRIM,102)NMAX,FXX,RO,TOL
  102 FORMAT(8X,'CONV INCOMPLETE IN CALSTP NMAX ',I5/8X,
     +       'FINAL GRADIENT',G12.5,'RO',G12.5,'TOLERANCE',G12.5)
      END
