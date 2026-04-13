      SUBROUTINE MULTI(ITER,RO,F,NE,NOE,U,NU,PHI,ART,E1,E2,
     +           NDSD,NOSUB,NNOD,NPOIN,NDIM,IEAXI,ECAM,ECAMAX)
C *******************************************************************
C
C               SOUS-PROGRAMME MULTI
C              ----------------------
C
C *******************************************************************
C CE S.P EST APPELLE PAR CALCU MODULE GDEFIN
C ...................................................................
      DOUBLE PRECISION A,ART,E1,E2,ECAL,ECAM,ECAMAX,F,GR,ECAU,ECAUD,
     +                 RO,U,V,W,PHI,S1,S2
      DIMENSION ART(NPOIN,NDIM,NDIM,*),
     +          F(NPOIN,NDIM,NDIM,*),U(NOE,NDIM,2),GR(9),
     +          PHI(NPOIN,NNOD,NDIM,*),NU(NNOD,*),E1(NDSD),E2(NDSD),
     +          NOSUB(NE)
  101 FORMAT(1X,'ITER',I3,' ERR REL MOYENNE',G15.5,
     +      ' VARIATION REL',G15.5,' ERR REL MAXI',G15.5)
C
C     ACTUALISATION OF THE MULTIPLIER OF GRADU = F
C
      IMPRIM = IINFO('I')
      ECAM   = 0.
      ECAMAX = 0.
      DO 1 L = 1,NE
      NDSDE  = NOSUB(L)
      DO 1 LL = 1,NPOIN
         CALL GRAD(L,LL,NOE,U,NU,GR,PHI,NNOD,NPOIN,NDIM,IEAXI)
         S1  = 0.
         S2  = 0.
         P11 = RO*E1(NDSDE)
         DO 2 I =1,NDIM
              GR((I-1)*NDIM+I) = 1. + GR((I-1)*NDIM+I)
              DO 2 J = 1,NDIM
                 A               = GR((J-1)*NDIM+I) - F(LL,I,J,L)
                 ART(LL,I,J,L)   = ART(LL,I,J,L) - P11 * A
                 S1              = S1 +A**2
                 S2              = S2 + GR((J-1)*NDIM+I)**2
    2    CONTINUE
         ECAL = S1/S2
         ECAM = ECAM+ECAL
         IF(ECAL .GT. ECAMAX) ECAMAX = ECAL
    1 CONTINUE
      ECAM   = SQRT(ECAM/(NE*NPOIN))
      ECAMAX = SQRT(ECAMAX)
      ECAUD = 0
      ECAU  = 0
      IF ( ITER .GT. 1) THEN
         DO 3 I = 1,NOE
         DO 3 J = 1,NDIM
            ECAU  = ECAU + (U(I,J,2) - U(I,J,1))**2
            ECAUD = ECAUD + U(I,J,1)**2
    3    CONTINUE
      END IF
      DO 4 I = 1,NOE
      DO 4 J = 1,NDIM
         U(I,J,2) = U(I,J,1)
    4 CONTINUE
      IF (ITER .GT. 1) THEN
         ECAU = SQRT(ECAU/ECAUD)
      ELSE
         ECAU = 0.
      END IF
      WRITE (IMPRIM,101) ITER,ECAM,ECAMAX,ECAU
      END
