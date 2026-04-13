      SUBROUTINE RAFFIN(PT,NBPT)
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : POUR LE REMAILLAGE DE LA BOITE  ( BLINDAGE )
C     ---
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL G INRIA 1989
C     ..........................................................
      REAL PT(2,*),XYZ(2)
C
      NBINI0 = NBPT
      NBI    = NBPT
C     --- ENTRE 1 2, 2 3 , 3 4 ET 4 1 --
      PT(1,NBI + 1 )  =  0.3*PT(1,1) + 0.7*PT(1,2)
      PT(2,NBI + 1 )  =  0.3*PT(2,1) + 0.7*PT(2,2)
      PT(1,NBI + 2 )  =  0.7*PT(1,1) + 0.3*PT(1,2)
      PT(2,NBI + 2 )  =  0.7*PT(2,1) + 0.3*PT(2,2)
      PT(1,NBI + 3 )  =  0.3*PT(1,2) + 0.7*PT(1,3)
      PT(2,NBI + 3 )  =  0.3*PT(2,2) + 0.7*PT(2,3)
      PT(1,NBI + 4 )  =  0.7*PT(1,2) + 0.3*PT(1,3)
      PT(2,NBI + 4 )  =  0.7*PT(2,2) + 0.3*PT(2,3)
      PT(1,NBI + 5 )  =  0.3*PT(1,3) + 0.7*PT(1,4)
      PT(2,NBI + 5 )  =  0.3*PT(2,3) + 0.7*PT(2,4)
      PT(1,NBI + 6 )  =  0.7*PT(1,3) + 0.3*PT(1,4)
      PT(2,NBI + 6 )  =  0.7*PT(2,3) + 0.3*PT(2,4)
      PT(1,NBI + 7 )  =  0.3*PT(1,4) + 0.7*PT(1,1)
      PT(2,NBI + 7 )  =  0.3*PT(2,4) + 0.7*PT(2,1)
      PT(1,NBI + 8 )  =  0.7*PT(1,4) + 0.3*PT(1,1)
      PT(2,NBI + 8 )  =  0.7*PT(2,4) + 0.3*PT(2,1)
C
      NBPT = NBI + 8
      DO 1 I=1,2
         XYZ(I) = 0.
    1 CONTINUE
      DO 2 K=1,4
         DO 2 I=1,2
            XYZ(I) = XYZ(I) +  PT(I,K)
    2 CONTINUE
      DO 3 I=1,2
         XYZ(I) = XYZ(I) / 4.
    3 CONTINUE
C
      DO 5 K=NBINI0+1,NBPT
         DO 4 I=1,2
            PT(I,K) = INT( 0.85 * PT(I,K) + 0.15 * XYZ(I) )
    4    CONTINUE
    5 CONTINUE
      END
