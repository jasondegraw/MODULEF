      SUBROUTINE NEWT3(NDIM,NMAX,EPS2,RR,DLAM,FCOMPO,ITER,AN,AN1,GL)
C      RESOLUTION DU PROBLEME EN VALEURS SINGULIERES PAR
C      UNE METHODE DE NEWTON AVEC DAMPING ET ELIMINATION
C      DE F(NDIM) DANS LE CAS INCOMPRESSIBLE
C
       DIMENSION GL(3),DLAM(3),DX(3),D2X(3,3)
      EXTERNAL FCOMPO
       DOUBLE PRECISION EPS2,RR,DLAM,AN,AN1,GL,F1,DX,D2X,
     +                   F0,ALPHA
C
C                 INITIALISATION DES CONSTANTES D'ELASTICITE
      CALL FCOMPO(RR,DLAM,GL,F1,DX,D2X,INCOMP,-1)
        NDIM1 = NDIM-INCOMP
C
C                     *********************
C                     * BOUCLE DE NEWTON  *
C                     *********************
C
       DO 15 ITER1 = 1,NMAX
            ITER = ITER1
C                         CALCUL DU GRADIENT
            CALL FCOMPO(RR,DLAM,GL,AN1,DX,D2X,INCOMP,1)
            F0 = F1
C                         INVERSION HESSIEN
            CALL INVR32(DX,D2X,NDIM1)
C                         ACTUALISATION
            AN = 0.D0
            DO 150 I = 1,NDIM1
                 GL(I) = GL(I)-DX(I)
                 AN = AN+DX(I)**2
  150      CONTINUE
C                        TESTS ET DAMPING EVENTUEL
           CALL FCOMPO(RR,DLAM,GL,F1,DX,D2X,INCOMP,0)
           IF(AN.LT.EPS2) RETURN
           IF(F1.GE.F0)THEN
C                       DAMPING
                ALPHA = 1.
                DO 153 J = 1,20
                     ALPHA = ALPHA*.5
                     DO 1530 I = 1,NDIM1
 1530                  GL(I) = GL(I)+DX(I)*ALPHA
                     CALL FCOMPO(RR,DLAM,GL,F1,DX,D2X,INCOMP,0)
                     IF(F1.LT.F0) GO TO 15
  153           CONTINUE
         ITER = -ITER
         RETURN
         END IF
   15 CONTINUE
       END
