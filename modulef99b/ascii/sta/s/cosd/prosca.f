       SUBROUTINE PROSCA(A,B,C,S1,N,IFLAG)
C ......................................................................
C        SOUS PROGRAMME PROSCA
C FORTRAN CORRESPONDANT A VERSION SIMPLIFIE DU SOUS PROGRAMME HARWELL MC
C CALCUL DU PRODUIT SCALAIRE
C ......................................................................
C PROGRAMMEUR: D LEROY INRIA
C ......................................................................
       DOUBLE PRECISION S
       DIMENSION A(*),B(*)
       S=0.D00
       DO 5 I=1,N
    5  S=S+DBLE(A(I))*DBLE(B(I))
       IFLA1=IFLAG+1
        GO TO (10,20,30,40),IFLA1
   10  S=DBLE(C)+S
       S1=SNGL(S)
       RETURN
   20  S=DBLE(C)-S
       S1=SNGL(S)
       RETURN
   30  S=-DBLE(C)+S
       S1=SNGL(S)
       RETURN
   40  S=-DBLE(C)-S
       S1=SNGL(S)
       END
