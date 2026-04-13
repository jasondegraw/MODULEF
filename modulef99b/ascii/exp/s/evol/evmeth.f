      SUBROUTINE EVMETH(NOPT,NQ,A)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  SOUS PROGRAMME EVMETH
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT  :  DEFINIR LES COEFFICIENTS LA METHODE A NQ PAS.
C  ===    LES COEFFICIENTS SONT DONNES DANS L ORDRE SUIVANT:
C          PB DU 1.IER ORDRE : LES ALPHA PUIS LES BETA
C          PB DU 2.ND  ORDRE :
C            SANS AMORTISSEMENT : LES ALPHA PUIS LES BETA
C            AVEC AMORTISSEMENT : LES ALPHA,LES BETA PUIS LES GAMMA
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  P.L. GEORGE  . INRIA NOVEMBRE 1980
C  ............................................................
      DIMENSION A(*)
      IF (NOPT.GE.2) GO TO 10
      GO TO (1,2,3,4) , NQ
C
    1 A(1)  =-1.000
      A(2)  = 1.000
      A(3)  = 0.000
      A(4)  = 1.000
      RETURN
C
    2 A(1)  = 1.0/3.0
      A(2)  =-4.0/3.0
      A(3)  = 1.000
      A(4)  = 0.000
      A(5)  = 0.000
      A(6)  = 2.0/3.0
      RETURN
C
    3 A(1)  =-2.0/11.0
      A(2)  = 9.0/11.0
      A(3)  =-18.0/11.0
      A(4)  = 1.000
      A(5)  = 0.000
      A(6)  = 0.000
      A(7)  = 0.000
      A(8)  = 6.0/11.0
      RETURN
C
    4 A(1)  = 3.0/25.0
      A(2)  =-16.0/25.0
      A(3)  = 36.0/25.0
      A(4)  =-48.0/25.0
      A(5)  = 1.000
      A(6)  = 0.000
      A(7)  = 0.000
      A(8)  = 0.000
      A(9)  = 0.000
      A(10) = 12.0/25.0
      RETURN
C
C  PB DU SECOND ORDRE EN TEMPS
C     SANS AMORTISSEMENT
C
   10 CONTINUE
      IF (NOPT.GE.4) GO TO 20
      GO TO (11,12,13,14),NQ
C
   11 STOP
C
   12 A(1)  = 1.000
      A(2)  =-2.000
      A(3)  = 1.000
      A(4)  = 0.000
      A(5)  = 0.000
      A(6)  = 1.000
      RETURN
C
   13 CONTINUE
      A(1)  =-1.000
      A(2)  = 4.000
      A(3)  =-5.000
      A(4)  = 2.000
      A(5)  = 0.000
      A(6)  = 0.000
      A(7)  = 0.000
      A(8)  = 1.000
      RETURN
C
   14 CONTINUE
      A(1)  = 11./12.
      A(2)  =-56./12.
      A(3)  = 114./12.
      A(4)  =-104/12.
      A(5)  = 35./12.
      A(6)  = 0.000
      A(7)  = 0.000
      A(8)  = 0.000
      A(9)  = 0.000
      A(10) = 1.000
      RETURN
C
C  PB DU SECOND ORDRE EN TEMPS
C   AVEC AMORTISSEMENT
C
   20 CONTINUE
      GO TO (21,22,23),NQ
C
   21 STOP
C
   22 CONTINUE
      A(1)  = 1.000
      A(2)  =-2.000
      A(3)  = 1.000
      A(4)  = 0.250
      A(5)  = 0.500
      A(6)  = 0.250
      A(7)  =-0.500
      A(8)  = 0.000
      A(9)  = 0.500
      RETURN
C
   23 CONTINUE
      A(1)  =-1.000
      A(2)  = 4.000
      A(3)  =-5.000
      A(4)  = 2.000
      A(5)  = 0.000
      A(6)  = 0.000
      A(7)  = 0.000
      A(8)  = 1.000
      A(9)  =-1.0/3.0
      A(10) = 1.500
      A(11) =-3.000
      A(12) =11.0/6.0
      END
