       SUBROUTINE VP3TRI(B1,B2,B3,C1,C2,C3INV,PI3,DLAM,VPROP,EPS)
C *******************************************************************
C    BUT : CALCUL DES VALEURS ET VECTEURS PROPRES D'UNE MATRICE
C    ---   TRIDIAGONALE SYMETRIQUE 3*3.LE CALCUL SE FAIT PAR UNE
C          METHODE DIRECTE.LES RACINES DU
C          POLYNOME CARACTERISTIQUE SONT CALCULEES PAR LES
C          FORMULES TRIGONOMETRIQUES DE RESOLUTION D'UNE EQUATION
C          IRREDUCTIBLE DU 3EME DEGRE
C -------------------------------------------------------------------
C     ENTREES: B1,B2,B3  = COEFFICIENTS DE LA DIAGONALE
C              C1,C2     = SOUS DIAGONALE
C              C3INV     = 1./3.
C              PI3       = PI/3.
C              EPS       = PRECISION DE L'ORDINATEUR
C     SORTIES: DLAM(3)   = VALEURS PROPRES RANGEES PAR ORDRE CROISSANT
C              VPROP(3,3)  =  VECTEURS PROPRES
C --------------------------------------------------------------------
       DOUBLE PRECISION B1,B2,B3,C1,C2,C3INV,PI3,DLAM,VPROP
        DOUBLE PRECISION VPROP1,VPROPE,DLAME
        DIMENSION DLAM(3),DLAME(3),VPROP(3,3),VPROPE(3,3),
     +                VPROP1(2,2)
        DOUBLE PRECISION EPS,V1,V3,A,B,P3,Q,ALPHA3,AN,D1,D2,D3
C
C             PREMIER CAS: C1 ET C2 NON NULS
C             ============
        IF(ABS(C1).GT.EPS.AND.ABS(C2).GT.EPS) THEN
C
C                      PREMIER SOUS CAS DU PREMIER CAS: B1 NE B3
                      IF(ABS(B1-B3).GT.EPS) THEN
C
C              POLYNOME CARACTERISTIQUE
       A = (B1+B2+B3)*C3INV
       B = (B1**2+B2**2+B3**2)*.5D0+C1**2+C2**2
       P3 = B*C3INV-A**2*.5D0
       Q  =  B1*B2*B3-B1*C2**2-B3*C1**2-A*(2.5D0*A**2-B)
C
C             VALEURS PROPRES
       AN = 2.D0*SQRT(P3)
       ALPHA3 = ACOS(Q*4.D0/AN**3)*C3INV
       D1 =   AN*COS(ALPHA3)+A
         D2 = A-AN*COS(ALPHA3+PI3)
         D3 = A-AN*COS(ALPHA3-PI3)
C                    RANGEMENT PAR ORDRE CROISSANT
        V3 = MAX(D1,D2)
        V1 = MIN(D1,D2)
        IF(D3.GT.V3) THEN
             DLAM(1) = V1
             DLAM(2) = V3
             DLAM(3) = D3
       ELSE
             DLAM(1) = MIN(V1,D3)
             DLAM(2) = MAX(V1,D3)
             DLAM(3) = V3
       END IF
C
C                CALCUL DES VECTEURS PROPRES
        DO 1 I = 1,3
               V1 = C1/(DLAM(I)-B1)
               V3 = C2/(DLAM(I)-B3)
               VPROP(2,I) = 1.D0/SQRT(1.D0+V1**2+V3**2)
               VPROP(1,I) = V1*VPROP(2,I)
               VPROP(3,I) = V3*VPROP(2,I)
    1  CONTINUE
C
C             2EME SOUS CAS DU PREMIER CAS:B1 = B3 = VALEUR PROPRE
                      ELSE
        D1 = B1
        P3 = (B1+B2)*.5D0
        AN = SQRT((B1-B2)**2*.25D0 +C1**2+C2**2)
        D2 = P3-AN
        D3 = P3+AN
C                    RANGEMENT PAR ORDRE CROISSANT
        V3 = MAX(D1,D2)
        V1 = MIN(D1,D2)
        IF(D3.GT.V3) THEN
             DLAM(1) = V1
             DLAM(2) = V3
             DLAM(3) = D3
       ELSE
             DLAM(1) = MIN(V1,D3)
             DLAM(2) = MAX(V1,D3)
             DLAM(3) = V3
       END IF
C                    CALCUL DES VECTEURS PROPRES
       DO 2 I = 1,3
                                 IF (ABS(DLAM(I)-B1).GT.EPS) THEN
              V1 = 1.D0/(DLAM(I)-B1)
              V3 = C2*V1
              V1 = V1*C1
              VPROP(2,I) = 1.D0/SQRT(1.+V1**2+V3**2)
              VPROP(1,I) = V1*VPROP(2,I)
              VPROP(3,I) = V3*VPROP(2,I)
                           ELSE
            V3 = -C1/C2
            VPROP(1,I) = 1.D0/SQRT(1.D0+V3**2)
            VPROP(3,I) = V3*VPROP(1,I)
            VPROP(2,I) = 0.D0
                           END IF
    2   CONTINUE
                      END IF
                      RETURN
       END IF
C
C                     DEUXIEME CAS:C2  =  0
C                    =============
       IF(ABS(C2).LT.EPS) THEN
             CALL VP2TRI(B1,B2,C1,EPS,DLAME,VPROP1)
             DLAME(3) = B3
             VPROPE(1,3) = 0.
             VPROPE(2,3) = 0.
             VPROPE(3,3) = 1.D0
             VPROPE(1,2) = VPROP1(1,2)
             VPROPE(2,2) = VPROP1(2,2)
             VPROPE(3,2) = 0.
             VPROPE(1,1) = VPROP1(1,1)
             VPROPE(2,1) = VPROP1(2,1)
             VPROPE(3,1) = 0.
C
C                  ORDONNER LES VALEURS PROPRES
            CALL CLASVP(DLAME,VPROPE,DLAM,VPROP)
            RETURN
       END IF
C
C                TROISIEME CAS: C1 = 0
C                =============
       IF(ABS(C1).LT.EPS) THEN
            CALL VP2TRI(B2,B3,C2,EPS,DLAME(2),VPROP1)
            DLAME(1) = B1
            VPROPE(1,1) = 1.D0
            VPROPE(2,1) = 0.
            VPROPE(3,1) = 0.
            VPROPE(1,2) = 0.
            VPROPE(2,2) = VPROP1(1,1)
            VPROPE(3,2) = VPROP1(2,1)
            VPROPE(1,3) = 0.
            VPROPE(2,3) = VPROP1(1,2)
            VPROPE(3,3) = VPROP1(2,2)
C
C               ORDONNER LES VALEURS PROPRES
            CALL CLASVP(DLAME,VPROPE,DLAM,VPROP)
       END IF
       END
