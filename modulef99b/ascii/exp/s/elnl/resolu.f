        SUBROUTINE RESOLU(M,NE,NOE,NDIM,NNOD,NPOIN,NGAUSS,IEAXI,NCLRL,
     +             TOL,PENAL,RR,E1,NDSD,NOSUB,NFAUX,COOR,PU,LATER,IBDC5,
     +             DBDC6,JLOGU,NU,DETC,PHI,IPRES,F,ART,ICODE,
     +             MAT4G,MAT5G,DMAT6G,MAT4U,MAT5U,DMAT6U,IMOD,U,R1AUX,
     +             R2AUX,R3AUX,GAUX,ZAUX,POID,FGRAD,ITERGC,ERROR,DERID1,
     +             NDIME,NFMATR,NIMATR,NFBA,NIB,FONINT,PRESS)
C ---------------------------------------------------------------
C    SOLUTION OF DISPLACEMENT PROBLEMS IN FINITE ELASTICITY    I
C    BY A CONJUGATE GRADIENT METHOD.CONTACT CONSTRAINTS MAY    I
C    BE IMPOSED AND ARE THEN TREATED BY PENALIZATION           I
C                                                              I
C    THIS SUBROUTINE IS CALLED BY CALCU...  DURING THE SOLUTIONI
C    OF THE GLOBAL PROBLEM BY AN AUGMENTED LAGRANGIAN METHOD   I
C ---------------------------------------------------------------
C    PROGRAMMEUR: PATRICK LE TALLEC   M.R.C. MADISON (U.S.A.)
C ---------------------------------------------------------------
C   INPUT :
C   -------
C     NE        INT   NUMBER OF FINITE ELEMENTS
C     NOE       INT   NUMBER OF NODES
C     NNOD      INT   NUMBER OF NODES PER ELEMENT
C     NPOIN     INT   NUMBER OF INTEGRATION POINTS FOR THE
C                     INCOMPRESSIBILITY TERMS  PER ELEMENT
C     NGAUSS    INT   NUMBER OF INTEGR. POINTS FOR THE STIFFNESS
C     IEAXI     INT   1 AXISYMMETRIC
C                     0 ELSE
C     NCLRL     INT   NUMBER OF CONTACT LINEAR CONSTRAINTS
C     TOL       REAL  REQUIRED ACCURACY=EPSI*(F-UX)**2/UX**2
C     PENAL     REAL  PENALTY COEFFICIENT FOR THE CONTACT
C     RR        REAL  REGULARIZATION COEFFICIENT
C     E1        REAL  FIRST MOONEY RIVLIN COEFFICIENT
C     NFAUX     INT   NUMBER OF THE FILE WHERE THE GRADIENT OF THE
C                     SHAPE FUNCTIONS ARE STORED
C   INPUT ARRAYS :
C   --------------
C     COOR(3,NOE)           REAL     NODES COORDINATES(SIMPLE PRECISION)
C     PU(NDIM,NOE)          REAL     PERMANENT FORCES AT EACH NODE
C     IBDC5(1)              INT      NUMBER OF DOF ON CONTACT
C     DBDC6(1)              REAL     COEFFICIENTS IN THE LINEAR
C                                    RELATIONS OF CONTACT
C     LATER(NCLRL)          LOGICAL  .TRUE. MEANS UNILATERAL CONTACT
C     JLOGU(NOE,NDIM)       INT      INDICATES NODES WITH
C                                    FIXED DISPLACEMENTS IF JLOG(I)=1
C     NU(NNOD,NE)           INT      NUMBER OF THE NODES OF EACH ELEMENT
C     DETC(NPOIN,NE)        REAL     VOLUME OF EACH ELEMENT
C     PHI(NPOIN,NNOD,I,NE)  REAL     GRADIENT OF THE BASIS FUNCTIONS
C                                    THE CENTER OF EACH ELEMENT IN THE
C                                    DIRECTION I(I=1,2,3)
C     PRE(1)                REAL     VALUES OF EXTERNAL IMPOSED PRESSURE
C     F(NPOIN,NDIM,NDIM,NE) REAL     DEFORMATION GRADIENT
C     ART(NPOIN,NDIM,NDIM,NE) REAL   MULTIPLIER OF THE CONSTRAINT
C                                    BETWEEN F AND THE DISPLACEMENT
C                                    GRADIENT
C     MAT4,MAT5,DMAT6       REAL     PRECONDITIONNING MATRICES IN THE
C                                    DIRECTION X(X=U,V,W)
C     U                     REAL     INITIAL GUESS FOR DISPLACEMENTS
C
C  OUTPUT :
C  --------
C     U                     REAL  SOLUTION IN DISPLACEMENTS
C     ITERGC                INT   NUMBER OF ITERATION CARRIED OUT
C     ERROR                 REAL  SUM OF THE SQUARE OF THE LOCAL RESIDU
C
C   N.B.:THIS ERROR IS REQUIRED TO BE LESS THAN
C         EPSI*NORME(R1AUX)**2*NORME(F-GRADU)**2/NORME(GRADU)**2
C
C  AUXILIARY VARIABLES   R1AUX,R2AUX,R3AUX,GAUX,ZAUX
C                        (REAL OF DIMENSION NDIM*NOE)
C                        POID(NGAUSS),FGRAD(NGAUSS,NNOD,NDIM)
C
C --------------------------------------------------------------------
      LOGICAL FONINT
      EXTERNAL DERID1,PRESS
      COMMON /ALB/NEB,NZB(15)
      DOUBLE PRECISION PENAL,TOL,RR,E1,R1AUX,DBDC6,DETC,PRE,DMAT6U,
     +   U,R2AUX,R3AUX,ZAUX,GAUX,ERROR,RO,DJ0,
     +   XNORME,XNORM1,XNORM2,GAMMA,F,ART,PU,PHI,POID,FGRAD,
     +   SL,DET,TMAX,TOL2,TOL1,NORFGR,NORGRA,GR,DERID1,DMAT6G,PRESS
      LOGICAL LATER
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      DIMENSION M(*),COOR(NDIME,NOE),R1AUX(*),LATER(*),IBDC5(*),
     +          DBDC6(*),JLOGU(NOE,NDIM),IPRES(*),
     +          NU(NNOD,NE),DETC(NPOIN,NE),PHI(NPOIN,NNOD,NDIM,NE),
     +          MAT4U(*),MAT5U(*),DMAT6U(*),MAT4G(*),
     +          MAT5G(*),DMAT6G(*),U(NOE,NDIM),R2AUX(*),R3AUX(*),
     +          ZAUX(*),GAUX(*),PU(NDIM,NOE),
     +          F(NPOIN,NDIM,NDIM,NE),ART(NPOIN,NDIM,NDIM,NE),
     +          POID(NGAUSS),SL(9),FGRAD(NGAUSS,NNOD,NDIM),GR(9),
     +          E1(NDSD),NOSUB(NE)
C
C     ==================================
C     = UPDATE THE RIGHT HAND SIDE     =
C     ==================================
C     INITIALISATION OF THE RIGHT HAND SIDE
C
      NDINC=NDIM
      IF(IEAXI.EQ.1) NDINC=2
      NTDL = NDINC*NOE
      DO 11 I = 1,NOE
      DO 11 J = 1,NDINC
         R1AUX((J-1)*NOE+I)       = PU(J,I)
         IF (JLOGU(I,J) .EQ. 1)   U(I,J) = PU(J,I)
   11 CONTINUE
C     LOOP ON ELEMENTS
C     ----------------
      NORGRA = 0.
      NORFGR = 0.
      DO 12 L = 1,NE
      NDSDE   = NOSUB(L)
      DO 12 LL=1,NPOIN
C     --- ELEMENT INTEGRATION OF  F + ART ----
         DO 13 I = 1,NDIM
         DO 13 J = 1,NDIM
            SL((J-1)*NDIM+I) = -RR*E1(NDSDE) * F(LL,I,J,L) -
     +      ART(LL,I,J,L)
   13    CONTINUE
         DET = DETC(LL,L)
         DO 14 I = 1,NNOD
         DO 14 K = 1,NDIM
            NI        = NU(I,L) + (K-1)*NOE
            DO 14 J = 1,NDIME
            R1AUX(NI) = R1AUX(NI) - DET * SL((J-1)*NDIM+K) *
     +                  PHI(LL,I,J,L)
   14  CONTINUE
      IF (IEAXI.NE.0) THEN
           DO 140 I=1,NNOD
                NI=NU(I,L)
                R1AUX(NI)=R1AUX(NI)-DET*SL(9)*PHI(LL,I,3,L)
                NI=NI+2*NOE
                R1AUX(NI)=R1AUX(NI)+DET*SL(7)*PHI(LL,I,3,L)
  140      CONTINUE
      END IF
C
C      CALCUL DE NORME(F-GRADU),NORME(GRADU)
C
       CALL GRAD(L,LL,NOE,U,NU,GR,PHI,NNOD,NPOIN,NDIM,IEAXI)
       DO 15 I = 1,NDIM
          GR((I-1)*NDIM+I) = GR((I-1)*NDIM+I) + 1.
   15  CONTINUE
       DO 1 I = 1,NDIM
       DO 1 J = 1,NDIM
            NORFGR = NORFGR + (F(LL,I,J,L)-GR((J-1)*NDIM+I))**2
            NORGRA = NORGRA + GR((J-1)*NDIM+I)**2
    1  CONTINUE
   12 CONTINUE
C
C     COMPUTE THE REQUIRED ACCURACY
C     -----------------------------
      TOL1 = 0.
      DO 10 I = 1,NTDL
   10    TOL1 = TOL1+R1AUX(I)**2
      TOL1 = TOL1*TOL*NORFGR/NORGRA
      IF(TOL .EQ. 1.) TOL1 = 0.0001
C
C     ==========================
C     =     INITIALISATION     =
C     ==========================
C     1) COMPUTE THE RIGHT HAND SIDE OF THE GRADIENT
C     ----------------------------------------------
      CALL PRESSU(M,NE,NOE,NNOD,NPOIN,NGAUSS,NDIM,RR,E1,NDSD,NOSUB,NFAUX
     +           ,COOR,ICODE,MAT4G,MAT5G,DMAT6G,R1AUX,JLOGU
     +            ,NU,DETC,PHI,IEAXI,IPRES,U,POID,FGRAD,R2AUX,R3AUX,
     +            DERID1,NDIME,FONINT,PRESS)
C     ADD PENALTY TERM
C
      CALL ACTUAB(NE,NOE,NDIM,NCLRL,IBDC5,DBDC6,LATER,U,
     +            PENAL,R2AUX,R3AUX)
        DO 4 I = 1,NOE
        DO 4 J = 1,NDINC
           IF (JLOGU(I,J) .EQ. 1) R2AUX((J-1)*NOE+I)       = 0.0
    4   CONTINUE
C     2)  COMPUTE THE GRADIENT
      IF (IMOD .EQ. 2) THEN
C        ----------------------------------
C        ------     MATRICE AMAT     ------
         CALL DRCRID(3,NTDL,1,MAT4U,MAT5U,DMAT6U,R2AUX,GAUX)
      ELSE IF (IMOD .EQ. 1) THEN
C         --------------------------------
C         -----     MATRICE MUA      -----
          CALL DRCH1D(MAT4U,DMAT6U,R2AUX,NTDL,1,2,GAUX)
      ELSE IF (IMOD .EQ. 3) THEN
C         ----------------------------------
C         -----     MATRICE MUA  MS    -----
          WRITE (-NFBA,REC = NEB+1) (R2AUX(I) ,I =1,NTDL)
          CALL DRCHPS(M,3,0,0,0,NFMATR,NIMATR,NFBA,NIB,0,0,NFBA,NIB)
          READ (-NFBA,REC = NEB+1) (GAUX(I) ,I =1,NTDL)
      END IF
C     3) DESCENT DIRECTION AND RESIDU
C     -------------------------------
      ITERGC = 0
      ERROR  = 0.0
      XNORME = 0.D0
      DO 2 I = 1,NTDL
         ZAUX(I) = GAUX(I)
         ERROR   = ERROR+GAUX(I)**2
         XNORME  = XNORME + GAUX(I)*R2AUX(I)
    2 CONTINUE
      IF(ERROR.LT.TOL1*RINFO('PETIT'))RETURN
      DJ0 =  -XNORME
C
C     ==================
C     =   ITERATIONS   =
C     ==================
      TMAX  = SQRT(NOE*1.)/3.
      ITMAX = INT(TMAX)+40
      DO 3 ITERGC = 1,ITMAX
C        1) COMPUTE THE STEP RO
C        ----------------------
         TOL2 = TOL1*XNORME/ERROR
         CALL CALSTP(NE,NOE,NNOD,NPOIN,NGAUSS,NCLRL,NDIM,RR,E1,NDSD,
     +               NOSUB,NFAUX,LATER,IBDC5,DBDC6,NU,DETC,PHI,
     +               U,GAUX,ZAUX,POID,FGRAD,DJ0,XNORME
     +               ,TOL2,ITERGC,PENAL,R2AUX,R3AUX,RO,ICODE,MAT4G,
     +               MAT5G,DMAT6G,DERID1,IEAXI)
C
C        2) UPDATE U,V,W
C        ---------------
         DO 30 I = 1,NOE
         DO 30 J = 1,NDINC
            U(I,J) = U(I,J) - RO*ZAUX((J-1)*NOE+I)
   30    CONTINUE
C        3) COMPUTE THE RIGHT HAND SIDE OF THE GRADIENT
C        ------------------------------------------
         CALL PRESSU(M,NE,NOE,NNOD,NPOIN,NGAUSS,NDIM,RR,E1,NDSD,NOSUB,
     +               NFAUX,COOR,ICODE,MAT4G,MAT5G,DMAT6G,
     +               R1AUX,JLOGU,NU,DETC,PHI,IEAXI,IPRES,
     +               U,POID,FGRAD,R2AUX,R3AUX,DERID1,NDIME,FONINT,PRESS)
C        ADD PENALTY TERM
C        ----------------
         CALL ACTUAB(NE,NOE,NDIM,NCLRL,IBDC5,DBDC6,LATER,U,
     +               PENAL,R2AUX,R3AUX)
        DO 40 I = 1,NOE
        DO 40 J = 1,NDINC
           IF (JLOGU(I,J) .EQ. 1) R2AUX((J-1)*NOE+I)       = 0.0
   40   CONTINUE
C        TEST ON THE ERROR
C        -----------------
         ERROR = 0.0
         DO 32 I=1,NTDL
            ERROR = ERROR+R2AUX(I)**2
   32    CONTINUE
         IF(IINFO('BAVARD').GT.6) WRITE (IMPRIM,102)ITERGC,ERROR,RO
  102    FORMAT(5X,'ITER',I4,' RESIDU ',G12.5,'STEP OF DESC',G12.5)
         IF (ERROR .LT. TOL1) RETURN
C        4)  COMPUTE THE GRADIENT
         IF (IMOD .EQ. 2) THEN
C           --------------------------------
C           ------    MATRICE AMAT    ------
            CALL DRCRID(3,NTDL,1,MAT4U,MAT5U,DMAT6U,R2AUX,R3AUX)
      ELSE IF (IMOD .EQ. 1) THEN
C         ---------------------------------
C         -----     MATRICE MUA      -----
          CALL DRCH1D(MAT4U,DMAT6U,R2AUX,NTDL,1,2,R3AUX)
      ELSE IF (IMOD .EQ. 3) THEN
C         ----------------------------------
C         -----     MATRICE MUA  MS    -----
          WRITE (-NFBA,REC = NEB+1) (R2AUX(I) ,I =1,NTDL)
          CALL DRCHPS(M,3,0,0,0,NFMATR,NIMATR,NFBA,NIB,0,0,NFBA,NIB)
          READ (-NFBA,REC = NEB+1) (R3AUX(I) ,I =1,NTDL)
      END IF
C        5) DESCENT DIRECTION AND RESIDU
C        -------------------------------
         XNORM1 = 0.D0
         XNORM2 = 0.D0
         DO 33 I=1,NTDL
            XNORM1 = XNORM1+R2AUX(I)*R3AUX(I)
            XNORM2 = XNORM2+R2AUX(I)*(R3AUX(I)-GAUX(I))
   33    CONTINUE
         GAMMA  = XNORM2/XNORME
         XNORME = XNORM1
         DJ0    = 0.D0
         DO 34 I = 1,NTDL
            GAUX(I) = R3AUX(I)
            ZAUX(I) = R3AUX(I)+GAMMA*ZAUX(I)
   34       DJ0 = DJ0-R2AUX(I)*ZAUX(I)
    3 CONTINUE
C
C     END ITERATION
C
      WRITE(IMPRIM,101)ITERGC,ERROR,TOL1
  101 FORMAT(4X,'INCOMPLETE CONVERGENCE OF CONJUGATE GRADIENT',/,1X,
     +       '    ITER = ',I5,'RESIDU = ',G13.5,'L2 NORME RHS',G12.5)
      END
