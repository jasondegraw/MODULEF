      SUBROUTINE PRESSU(M,NE,NOE,NNOD,NPOIN,NGAUSS,NDIM,RR,E1,NDSD,
     +   NOSUB,NFAUX,COOR,ICODE,MAT4G,MAT5G,DMAT6G,R1AUX,JLOGU,NU,
     +   DETC,PHI,IEAXI,IPRES,U,POID,FGRAD,R2AUX,R3AUX,DERID1,
     +   NDIME,FONINT,PRESS)
C -------------------------------------------------------------
C     COMPUTES THE RIGHT HAND SIDE WITHOUT PENALIZATION OF
C     THE GRADIENT EQUATION IN THE CONJUGATE GRADIENT SOLUTION
C     OF THE DISPLACEMENT PROBLEM INSIDE AN AUGMENTED LAGRANGIAN
C     SOLUTION OF FINITE ELASTICITY PROBLEMS
C = ================================================================
C  PROGRAMMEUR : PATRICK LE TALLEC L.C.P.C. SEPTEMBRE 1984
C -----------------------------------------------------------------
C   INPUT :
C   -------
C     NE                       INT  NUMBER OF FINITE ELEMENTS
C     NOE                      INT  NUMBER OF NODES
C     NNOD                     INT  NUMBER OF NODES PER ELEMENT
C     NPOIN                    INT  NUMBER OF INTEGRATION POINTS FOR THE
C                                   INCOMPRESSIBILITY TERMS  PER ELEMENT
C     NGAUSS                   INT  NUMBER OF INTEG. POINTS FOR
C                                   THE STIFFNESS
C     RR                       REAL REGULARIZATION COEFFICIENT
C     E1                       REAL FIRST MOONEY RIVLIN COEFFICIENT
C     NFAUX                    INT  NUMBER OF THE FILE WHERE THE GRAD
C                                   OF THE SHAPE FUNCTIONS ARE STORED
C     COOR(NDIME,NOE)          REAL NODES COORDINATES (SIMPLE PRECISION)
C     R1AUX(NOE,NDIM)          REAL RIGHT HAND SIDE OF THE PROBLEM IN
C                                   DISPLACEMENTS
C                                   (PERMANENT FORCES +CONTRIBUTION OF
C                                   F AND ART)
C     JLOGU(NOE,NDIM)               INT  INDICATES NODES WITH
C                                   FIXED DISPLACEMENTS IF JLOG(I) = 1
C     NU(NNOD,NE)              INT  NUMBER OF THE NODES OF EACH ELEMENT
C     DETC(NPOIN,NE)           REAL VOLUME OF EACH ELEMENT
C     PHI(NPOIN,NNOD,NDIM,NE)  REAL GRADIENT OF THE BASIS FUNCTIONS
C                                   AT THE CENTER OF EACH ELEMENT IN
C                                   THE DIRECTION I(I = 1,2,3)
C     IPRES(*)                 INT  NUMERO DES FACES ET NOEUDS SOUMIS
C                                   A PRESSION
C     IEAXI                    INT  NON NUL SI CALCUL AXISYMETRIQUE
C     U                        REAL SOLUTION IN DISPLACEMENTS
C     POID(NGAUSS)             REAL WEIGHT OF THE GAUSS POINTS
C     FGRAD(NGAUSS,NNOD,NDIM)       GRADIENT OF THE SHAPE
C                                   FUNCTIONS
C                                   N.B : THESE VALUES ARE READ ON
C                                   THE FILE NFAUX
C
C  OUTPUT :
C  --------
C     R2AUX(NOE,NDIM)               GRADIENT OF THE ENERGY BEFORE
C                                   PENALIZATION
C ..................................................................
      LOGICAL FONINT
      EXTERNAL DERID1,PRESS
      DIMENSION M(*),COOR(NDIME,NOE),R1AUX(NOE,NDIM),JLOGU(NOE,NDIM),
     +          NU(NNOD,NE),PHI(NPOIN,NNOD,NDIM,NE),
     +          IPRES(*),U(NOE,NDIM),MAT4G(*),MAT5G(*),DMAT6G(*),
     +          R2AUX(NOE,NDIM),FFU(3,3),DETC(NPOIN,NE),DFU(3,3),
     +          POID(NGAUSS),FGRAD(NGAUSS,NNOD,NDIM),R3AUX(NOE,NDIM),
     +          E1(NDSD),NOSUB(NE),NNU(4),NOFAC(4),NDT(3)
      DOUBLE PRECISION PHI,POID,FGRAD,DERID1,TAEK,TAEJ,TAEV,TAEI,R3AUX,
     +   RR,E1,R1AUX,DETC,U,R2AUX,FFU,DFU,DMAT6G,CTES,PRESS
      COMMON/COMPOR/LOI,NBRCT,NDSDT,NDSDE,CTES(100)
      DATA NOFAC/2,3,3,4/
C
C     INITIALIZATION OF R2AUX
C     -----------------------
      DO 1 I = 1,NOE
      DO 1 J = 1,NDIME
         R3AUX(I,J) = U(I,J) + COOR(J,I)
    1    R2AUX(I,J) = -R1AUX(I,J)
C
C                 MULTIPLICATION PAR DMAT6G
C                ==========================
C                   1 CAS NON AXISYMETRIQUE
             IF (IEAXI.EQ.0) THEN
      J1 =1
      DO 5 I=1,NOE
         J2 = MAT4G(I+1) - 1
         IF(J1.GT.J2) GO TO 51
         DO 52 J=J1,J2
            NOCOL = MAT5G(J)
            DO 520 K = 1 , NDIM
                   R2AUX(I,K)     = R2AUX(I,K) + R3AUX(NOCOL,K)
     +                              * DMAT6G(J)
                   R2AUX(NOCOL,K) = R2AUX(NOCOL,K) + R3AUX(I,K)
     +                              * DMAT6G(J)
  520       CONTINUE
   52   CONTINUE
C
C       LE COEFFICIENT DIAGONAL
C
   51   J2 = J2 + 1
        DO 53 K = 1 , NDIM
              R2AUX(I,K) = R2AUX(I,K) + R3AUX(I,K) * DMAT6G(J2)
   53   CONTINUE
        J1 = J2 + 1
    5 CONTINUE
C
C                   2 CAS AXISYMETRIQUE
              ELSE
      NDT(1)=0
      NDT(2)=MAT4G(NOE+1)
      NDT(3)=0
      NDINC=1+IEAXI
      IF(IEAXI.EQ.2) THEN
           DO 7 I=1,NOE
                R2AUX(I,3)=-R1AUX(I,3)
    7      R3AUX(I,3)=U(I,3)
      END IF
      J1 =1
      DO 8 I=1,NOE
         J2 = MAT4G(I+1) - 1
         IF(J1.GT.J2) GO TO 81
         DO 82 J=J1,J2
            NOCOL = MAT5G(J)
            DO 820 K = 1 , NDINC
                   R2AUX(I,K)     = R2AUX(I,K) + R3AUX(NOCOL,K)
     +                              * DMAT6G(J+NDT(K))
                   R2AUX(NOCOL,K) = R2AUX(NOCOL,K) + R3AUX(I,K)
     +                              * DMAT6G(J+NDT(K))
  820       CONTINUE
   82   CONTINUE
C
C       LE COEFFICIENT DIAGONAL
C
   81   J2 = J2 + 1
        DO 83 K = 1 , NDINC
              R2AUX(I,K) = R2AUX(I,K) + R3AUX(I,K) *
     +                            DMAT6G(J2+NDT(K))
   83   CONTINUE
        J1 = J2 + 1
    8 CONTINUE
      END IF
C     --------------------
C     LOOP ON THE ELEMENTS
C     --------------------
      IF( ICODE .EQ. 3) THEN
         REWIND NFAUX
         READ (NFAUX)
         DO 2 L = 1,NE
              NDSDE = NOSUB(L)
C
C             READ THE S.D. TAE
              READ (NFAUX) LE,L1,(POID(I),I = 1,NGAUSS)
              READ (NFAUX) LE,L1,(((FGRAD(K,I,J),K = 1,NGAUSS)
     +                    ,I = 1,NNOD),J = 1,NDIM)
              DO 20 K = 1,NGAUSS
                 TAEK = POID(K)
C                COMPUTE DISPLACEMENT GRADIENT IN THE GAUSS POINT K
                 DO 200 I = 1,NDIM
                    DO 230 J = 1,NDIM
  230               FFU(I,J) = 0.0
                    FFU(I,I) = 1.
  200            CONTINUE
                 DO 201 NP = 1,NNOD
                    NNP = NU(NP,L)
                    DO 2010 J = 1,NDIM
                       TAEJ     = FGRAD(K,NP,J)
                       DO 2010 JJ = 1,NDIM
                       FFU(JJ,J) = FFU(JJ,J)+U(NNP,JJ)*TAEJ
 2010               CONTINUE
  201            CONTINUE
C                COMPUTE THE GRADIENT OF THE STORED ENERGY FUNCTION
                 DO 202 I = 1,NDIM
                 DO 202 J = 1,NDIM
  202               DFU(I,J) = DERID1(1,I,J,FFU,FFU,E1(NDSDE),NDIM)
C                UPDATE R2AUX
                 DO 203 NP = 1,NNOD
                    NNP = NU(NP,L)
                    DO 2030 I = 1,NDIM
                       TAEI = FGRAD(K,NP,I)
                       DO 2030 J = 1,NDIM
 2030               R2AUX(NNP,J) = R2AUX(NNP,J)+TAEK*TAEI*DFU(J,I)
  203            CONTINUE
   20       CONTINUE
    2    CONTINUE
         ELSE IF( ICODE .EQ. 2) THEN
C
C           LOOP ON THE PRESSURE GAUSS POINTS
C           ---------------------------------
            DO 3 L =1 ,NE
               NDSDE   = NOSUB(L)
               DO 21 K = 1,NPOIN
                  TAEK = DETC(K,L)
                  DO 210 I = 1,NDIM
                  DO 2100 J = 1,NDIM
 2100                FFU(I,J) = 0.D0
  210             FFU(I,I) = 1.D0
               DO 211 NP = 1,NNOD
                  NNP      = NU(NP,L)
                  DO 211 NDI = 1,NDIM
                     TAEJ = PHI(K,NP,NDI,L)
                     DO 211 JJ  = 1,NDIM
                        FFU(JJ,NDI) = FFU(JJ,NDI)+U(NNP,JJ)*TAEJ
  211             CONTINUE
C                COMPUTE THE GRADIENT OF THE STORED ENERGY FUNCTION
                 DO 212 I = 1,NDIM
                 DO 212 J = 1,NDIM
  212               DFU(I,J) = DERID1(1,I,J,FFU,FFU,E1(NDSDE),NDIM)
C                UPDATE R2AUX
                 DO 213 NP = 1,NNOD
                    NNP = NU(NP,L)
                    DO 2130 I = 1,NDIM
                       TAEI = PHI(K,NP,I,L)
                       DO 2130 J = 1,NDIM
 2130               R2AUX(NNP,J) = R2AUX(NNP,J)+TAEK*TAEI*DFU(J,I)
  213            CONTINUE
   21       CONTINUE
    3    CONTINUE
        END IF
C
C        ADD THE PRESSURE FORCES
      IF(IPRES(2).GT.0)THEN
           IA=2
           DO 6 LL=1,IPRES(2)
                NREFAC=IPRES(IA+1)
                NTYFAC=IPRES(IA+2)
                NNOFAC=NOFAC(NTYFAC)
                DO 60 II=1,NNOFAC
   60           NNU(II)=IPRES(II+IA+2)
                CALL PRESIO(M,NREFAC,NTYFAC,NNOFAC,IEAXI,NDIME,NOE,
     +                      NNU,U,COOR,R2AUX,FONINT,PRESS)
                IA=IA+2+NNOFAC
    6      CONTINUE
      END IF
C
C       TAKE THE IMPOSED BOUNDARY DISPLACEMENTS INTO ACCOUNT
C       ----------------------------------------------------
        END
