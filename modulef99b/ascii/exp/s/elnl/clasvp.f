       SUBROUTINE CLASVP(DLAME,VPROPE,DLAM,VPROP)
C       BUT: ORDONNER LES VALEURS PROPRES D'UNE MATRICE 3.3
C
C        ENTREES : DLAME(3)  VALEURS PROPRES
C                  VPROPE(3,3) VECTEURS PROPRES
C        SORTIES :DLAM(3) VALEURS PROPRES RANGEES PAR ORDRE CROISSANT
C                  VPROP(3,3) VECTEURS PROPRES CORRESPONDANTS
        DOUBLE PRECISION DLAME,VPROPE,DLAM,VPROP
        DIMENSION DLAME(3),VPROPE(3,3),DLAM(3),VPROP(3,3),N(3)
C
C                    CLASSER LES VALEURS PROPRES
C      N(I) = NUMERO DE LA VP EN IEME POSITION
        DO 1 I = 1,3
    1   N(I) = I
C                 CLASSER LES 2 PREMIERES
       IF(DLAME(1).GT.DLAME(2)) THEN
              N(1) = 2
              N(2) = 1
       END IF
C                 PLACER LA 3EME
       IF(DLAME(3).LT.DLAME(N(2))) THEN
             N(3) = N(2)
             IF(DLAME(3).GE.DLAME(N(1))) THEN
                     N(2) = 3
             ELSE
                     N(2) = N(1)
                     N(1) = 3
             END IF
       END IF
C
C            AFFECTER
       DO 2 I = 1,3
            J = N(I)
            DLAM(I) =  DLAME(J)
            DO 2 K = 1,3
                  VPROP(K,I) = VPROPE(K,J)
    2  CONTINUE
       END
