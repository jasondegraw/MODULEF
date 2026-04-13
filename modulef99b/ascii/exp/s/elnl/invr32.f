          SUBROUTINE INVR32(R,A,NDIM)
C            INVERSION D'UN SYSTEME DE MATRICE A
C            PAR LA METHODE DE CROUT
C            A EST SYMETRIQUE PLEINE
C            DE RANG NDIM(NDIM = 1,2 OU 3)
C
C        ENTREES: A(NDIM,NDIM) =  MATRICE
C                 R  =  SECOND MEMBRE
C                 NDIM =  ORDRE DE LA MATRICE
C        SORTIES: R   =  RESULTAT
C
        DOUBLE PRECISION R,A,D11,D22,D33,L31,L32,L21
        DIMENSION A(3,3),R(3)
C
C                   NDIM = 1
       IF (NDIM.EQ.1) THEN
            R(1) = R(1)/A(1,1)
            RETURN
       END IF
C        FACTORISATION COMMUNE
        D11 = A(1,1)
        L21 = A(2,1)/D11
        D22 = A(2,2)-D11*L21**2
C
C               TRAITEMENT NDIM = 2
       IF (NDIM.EQ.2) THEN
C               DESCENTE
       R(2) = (R(2)-L21*R(1))/D22
C               REMONTEE
      R(1) = R(1)/D11-L21*R(2)
C               TRAITEMENT NDIM = 3
      ELSE
C        FIN FACTORISATION
      L31 = A(3,1)/D11
      L32 = (A(3,2)-D11*L31*L21)/D22
      D33 = A(3,3)-D11*L31**2-D22*L32**2
C         DESCENTE
      R(2) = R(2)-L21*R(1)
      R(3) = (R(3)-L31*R(1)-L32*R(2))/D33
C        REMONTEE
      R(2) = R(2)/D22-L32*R(3)
      R(1) = R(1)/D11-L31*R(3)-L21*R(2)
      END IF
      END
