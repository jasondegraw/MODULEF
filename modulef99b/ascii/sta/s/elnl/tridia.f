      SUBROUTINE TRIDIA(A,B1,B2,B3,C1,C2,V2,V3,AN)
C ...................................................................
C        TRIDIAGONALISATION D UNE MATRIECE 3*3 SYMETRIQUE
C -------------------------------------------------------------------
C         ENTREE: A(6) M DEMIE MATRICE INFERIEURE
C                 RANGEE LIGNE PAR LIGNE
C         SORTIES: BI  COEFFICIENTS DIAGONAUX
C                  CI   SOUS DIAGONALE
C                  V2,V3 VECTEUR DE REFLEXION DE HOUSEHOLDER
C                  AN = 2./NORME(V)
C -------------------------------------------------------------------
       DOUBLE PRECISION A,B1,B3,B2,C1,C2,V3,V2,AN,R1,R2,
     +         R3,Q2,Q3
         DIMENSION A(6)
       V3 = A(4)
       C1 = -SIGN(SQRT(A(4)**2+A(2)**2),A(2))
         V2 = A(2)-C1
       AN = 2.D0/(V2**2+V3**2)
       R2 = (A(3)*V2+A(5)*V3)*AN
       R3 = (A(5)*V2+A(6)*V3)*AN
        R1 = AN*.5D0*(V2*R2+V3*R3)
       Q2 = R2-V2*R1
       Q3 = R3-V3*R1
       B1 = A(1)
       B2 = A(3)-2.D0*V2*Q2
       B3 = A(6)-2.D0*V3*Q3
       C2 = A(5)-V2*Q3-V3*Q2
       END
