        SUBROUTINE DIRICA(NE,NOE,NDIM,IEAXI,U,NU,F,G,ART,RRR,
     &                  E1,E2,NDSD,NOSUB,PHI,NNOD,NPOIN,
     &                  FCOMPO,ANMAX,DIR)
C *******************************************************************
C CE S.P EST APPELLE PAR CALCU ,MODULE GDEFIN. RESOLUTION PAR
C LAGRANGIEN AUGMENTE D UN PB D ELASTICITE NON LINEAIRE
C ...................................................................
C PROGRAMMEUR : PATRICK LE TALLEC
C -------------------------------------------------------------------
C     RESOLUTION OF THE PROBLEM IN F = GRAD(U+X)
C          BY A NEWTON METHOD
C ...................................................................
C  ANMAX : EN ENTREE : PRECISION RELATIVE DEMANDEE
C          EN SORTIE : PRECISION ABSOLUE OBTENUE
       DOUBLE PRECISION U,F,G,ART,RRR,E1,E2,PHI,ANMAX,CTES,
     &  C3INV,PI3,RRMIN,EPS2,EPS,RR,RMIN,GR,A,AA,DET,DLAM,VPROP,
     &  GL9,GL,AN,AN1,GD,VPROP1,BAA,EPS1,DET3,
     &    C13,C23,C16,C43,C19,DIRL
      COMMON/CONS1/C13,C23,C16,C43,C19,DIRL
      EXTERNAL FCOMPO
      DIMENSION PHI(NPOIN,NNOD,NDIM,*),U(NOE,*),GR(9),
     &          F(NPOIN,NDIM*NDIM,*),G(NPOIN,NDIM,*),
     &          ART(NPOIN,NDIM*NDIM,*),NU(NNOD,*),
     &          E1(NDSD),E2(NDSD),NOSUB(NE),DIR(NDIM,NE),DIRL(3)
       DIMENSION A(3,3),GL9(9),GL(3),VPROP(9),AA(6),
     &            DLAM(3),VPROP1(3,3),BAA(3,3)
      COMMON /COMPOR/ LOI,NBRCT,NDSDT,NDSDE,CTES(100)
C                        CALCUL DE CONSTANTES
      C3INV = 1.D0/3.D0
      C13   = -C3INV
      C23   = -2.D0*C3INV
      C16   = C13*.5D0
      C43   = -4.D0*C3INV
      C19   = C3INV*C3INV
      PI3   = 4.D0*DATAN(1.D0)*C3INV
      RRMIN = 0.D0
      EPS1  = ANMAX*.01
      NMAX  = 15
      ITMAX = 0
      ANMAX = 0.
      NDIM2 = NDIM*NDIM
      INDIC = 0
      IMPRE = IINFO('BAVARD')
      IMPRIM = IINFO('I')
C     ----------------
C     LOOP ON ELEMENTS
C     ----------------
      DO 1 L  =  1,NE
         NDSDE  =  NOSUB(L)
         RR     =  RRR*E1(NDSDE)
         RMIN   =  RRMIN*E1(NDSDE)
         XISO   =  CTES(2*NDSD+NDSDE)
      DO 2 LL  =  1,NPOIN
C
C     COMPUTE A  =  GRAD-ART
C     --------------------
      CALL GRAD(L,LL,NOE,U,NU,GR,PHI,NNOD,NPOIN,NDIM,IEAXI)
       DO 10 I = 1,NDIM
       GR(I+(I-1)*NDIM) = GR(I+(I-1)*NDIM)+1.D0
       DO 10 J = 1,NDIM
            IJ = (J-1)*NDIM+I
            A(I,J) = RR*GR(IJ)-ART(LL,IJ,L)
   10  CONTINUE
C
      IF (XISO.GT.0.5) THEN
C       CAS ISOTROPE
C       ------------
C
C        COMPUTE AA,DET(A) AND DIAGONALIZE AA
C       ---------------------------------------
       IF(NDIM.EQ.3) THEN
             AA(1) = A(1,1)**2+A(1,2)**2+A(1,3)**2
             AA(2) = A(1,1)*A(2,1)+A(1,2)*A(2,2)+A(1,3)*A(2,3)
             AA(3) = A(2,1)**2+A(2,2)**2+A(2,3)**2
             AA(4) = A(1,1)*A(3,1)+A(1,2)*A(3,2)+A(1,3)*A(3,3)
             AA(5) = A(2,1)*A(3,1)+A(2,2)*A(3,2)+A(2,3)*A(3,3)
             AA(6) = A(3,1)**2+A(3,2)**2+A(3,3)**2
             DET = A(1,1)*(A(2,2)*A(3,3)-A(2,3)*A(3,2))
     &          +A(2,1)*(A(3,2)*A(1,3)-A(3,3)*A(1,2))
     &          +A(3,1)*(A(1,2)*A(2,3)-A(1,3)*A(2,2))
             EPS  = 1E-6*(AA(1)+AA(3)+AA(6))
             CALL VPM3D(AA,C3INV,PI3,EPS,DLAM,VPROP)
      ELSE
             AA(1) = A(1,1)**2+A(1,2)**2
             AA(2) = A(1,1)*A(2,1)+A(1,2)*A(2,2)
             AA(3) = A(2,1)**2+A(2,2)**2
             DET = A(1,1)*A(2,2)-A(1,2)*A(2,1)
             EPS  = 1E-6*(AA(1)+AA(3))
             CALL VP2TRI(AA(1),AA(3),AA(2),EPS,DLAM,VPROP)
      ENDIF
C
C                CALCUL DU SECOND MEMBRE ET INITIALISATION DES
C                    VALEURS SINGULIERES DE F
C                     =  =======================================
       EPS2    = EPS1*(DLAM(1) + DLAM(2))
       IF(NDIM .EQ. 3) EPS2 = EPS2 + EPS1*DLAM(3)
       DLAM(1) = SIGN(SQRT(DLAM(1)),DET)
       DO 12 I = 2,NDIM
   12  DLAM(I) = SQRT(DLAM(I))
      DO 13 I = 1,NDIM
   13  GL(I) = G(LL,I,L)
C
C
C               CALCUL DES VALEURS SINGULIERES DE F PAR NEWTON
C               ==============================================
C
      CALL NEWT3(NDIM,NMAX,EPS2,RR,DLAM,FCOMPO,ITER,AN,AN1,GL)
C
C          ACTION SI DESCENTE IMPOSSIBLE
C
           IF(ITER.LT.0) THEN
                 INDIC = INDIC+1
                 IF( IMPRE .GT. 6) WRITE (IMPRIM,402) LL,L,-ITER
  402            FORMAT(1X,'DESCENTE IMPOSSIBLE REDEMARRAGE
     +     EN DIVISANT CTES(2)',/,'ELEMENT LL  = ',I2,' L = ',I5,
     +     ' ITER = ',I5)
                GD = CTES(NDSD+NDSDE)
                CTES(NDSD+NDSDE) = MIN(E1(NDSDE)*1.E3,GD*1.E-2)
                DO 16 I = 1,NDIM
   16           GL(I) = G(LL,I,L)
              CALL NEWT3(NDIM,NMAX,EPS2,RR,DLAM,FCOMPO,ITER,AN,AN1,GL)
              CTES(NDSD+NDSDE) = GD
              CALL NEWT3(NDIM,NMAX,EPS2,RR,DLAM,FCOMPO,ITER,AN,AN1,GL)
           END IF
       RMIN = MAX(RMIN,AN1)
       ITMAX = MAX(ITMAX,ITER)
       ANMAX = MAX(AN,ANMAX)
C
       DO 15 I = 1,NDIM
   15  G(LL,I,L) = GL(I)
C
C             CALCUL DE F = VPROP*(GL/DLAM)*TVPROP*A
C             -------------------------------------
       DO 17 K = 1,NDIM
            GD = GL(K)/DLAM(K)
            DO 17 I = 1,NDIM
                 VPROP1(I,K) = VPROP((K-1)*NDIM+I)*GD
   17  CONTINUE
C
       DO 18 I = NDIM,1,-1
            DO 180 J = 1,I
                 BAA(I,J) = 0.D0
                 DO 1800 K = 1,NDIM
 1800            BAA(I,J) = BAA(I,J)+VPROP1(I,K)*VPROP((K-1)*NDIM+J)
  180       CONTINUE
C
            DO 181 J = I+1,NDIM
  181       BAA(I,J) = BAA(J,I)
            DO 182 J = 1,NDIM
                 GD = 0.D0
                 DO 1820 K = 1,NDIM
 1820            GD = GD+BAA(I,K)*A(K,J)
  182       F(LL,(J-1)*NDIM+I,L) = GD
   18  CONTINUE
C
C
      ELSE
C          CAS ANISOTROPE
C          --------------
C
C          INITIALISATION DE F
C
      EPS2=0.
      DO 14 I=1,NDIM
         DIRL(I) = DIR(I,L)
         DO 14 J=1,NDIM
         EPS2 = EPS2+A(I,J)**2
 14   CONTINUE
      EPS2 = 10*EPS1*EPS2
      DO 142 I=1,NDIM2
 142     GL9(I) = F(LL,I,L)
C
C               CALCUL DE F PAR NEWTON
C               ----------------------
C
      ITEST=0
 143  GD=0.
C
       CALL NEWT9(NDIM,NMAX,EPS2,RR,A,FCOMPO,ITER,AN,AN1,GL9,IEAXI,GD)
C
C               ACTION SI DESCENTE IMPOSSIBLE
C
      IF(ITER.LT.0) THEN
         INDIC = INDIC +1
         IF (ITEST.GT.10) THEN
             WRITE(IMPRIM,440)
440          FORMAT(' ERREUR DIRICA : ITEST >10 ITEST=NBRE DE'
     +              ,' REDEMARRAGES')
              STOP
         END IF
         ITEST=ITEST+1
         DO 144 IRD=1,4
            GD = GD-AN1+RR*.1
            IF(IMPRE .GT. 6) WRITE(IMPRIM,403)LL,L,-ITER,ITEST,IRD
            CALL NEWT9(NDIM,NMAX,EPS2,RR,A,FCOMPO,ITER,AN,AN1,GL9,
     +                 IEAXI,GD)
           IF (ITER.GT.0) GOTO 143
 144     CONTINUE
         WRITE (IMPRIM,441)
 441     FORMAT(' ERREUR DIRICA : IRD>4 IRD: NOMBRE DE FOIS OU RR A'
     +       , ' ETE AUGMENTE DANS UN REDEMARRAGE')
         STOP
      ENDIF
      RMIN  = MAX(RMIN,AN1)
      ITMAX = MAX(ITMAX,ITER)
      ANMAX = MAX(AN,ANMAX)
      DO 151 I=1,NDIM2
 151  F(LL,I,L)=GL9(I)
      ENDIF
    2 CONTINUE
      RRMIN = RMIN/E1(NDSDE)
    1 CONTINUE
C
        IF (IMPRE .GT. 4) WRITE (IMPRIM,401) ITMAX,ANMAX,RRMIN ,INDIC
  401   FORMAT(4X,'DIRICA : MAX ITER ',I3,' MAX ERROR ',G12.5,
     &         ' RRMIN ',G12.5,' NBRE REDEMARRAGES',I6)
  403  FORMAT(4X,'DESCENTE IMPOSSIBLE REDEMARRAGE LL=',I2,' L=',I5,
     &        ' ITER=',I5,' ITEST=',I2,' IDR=',I2)
      END
