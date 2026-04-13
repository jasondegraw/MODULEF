C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      SUBROUTINE SPCLEL(M,NOEFF,NOFR,NNR,NBNOE,NUNOE,COO4,NDIM,NCLRL,
     &            NMTRL,BDC5,LB5,BDC6,LB6,EPS)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C            VOIR COMMENTAIRES DANS SUBROUTINE SPCLRL
C                      CAS ELASTIQUE
C  .....................................................................
      INTEGER M(*),NOFR(NNR),NBNOE(NNR),NUNOE(*),NCLRL,NMTRL,BDC5(*)
      REAL COO4(NDIM,*),EPS
      DOUBLE PRECISION BDC6(*)
      IF(NCLRL .EQ. -1) THEN
C
        NMTRL = 2
        EPS   = 0.1
        NCLRL = 2*NBNOE(2) + 2*NBNOE(3)
      ELSEIF(NCLRL .GT. 0) THEN
        LB5 = 0
        LB6 = 0
        DO 4  J = 1 , 2
          IF(J .EQ. 1) THEN
            IREF1 = 2
            IREF2 = 4
          ELSEIF(J .EQ. 2) THEN
            IREF1 = 3
            IREF2 = 5
          END IF
          IA1  = 0
          IA2  = 0
          DO 1 I = 1 , MAX(IREF1,IREF2)-1
            IA2 = IA2 + NBNOE(I)
            IF( I .EQ. MIN(IREF1,IREF2)-1 ) THEN
              IA1 = IA2
            END IF
 1        CONTINUE
          ND = 2
          DO 3 K = 1 , ND
            DO 2 I = 1 , NBNOE(IREF1)
              LB5 = LB5 + 1
              BDC5(LB5) = 2
              LB6 = LB6 + 1
              BDC6(LB6) = 0.
                LB5 = LB5 + 1
                BDC5(LB5)   = NUNOE(IA1+I)
                LB5 = LB5 + 1
                BDC5(LB5) = K
                LB6 = LB6 + 1
                BDC6(LB6) = 1.
                LB5 = LB5 + 1
                BDC5(LB5)   = NUNOE(IA2+I)
                LB5 = LB5 + 1
                BDC5(LB5) = K
                LB6 = LB6 + 1
                BDC6(LB6) = -1.
 2          CONTINUE
 3        CONTINUE
 4      CONTINUE
        LB6 = LB6 * 2
      END IF
      END
