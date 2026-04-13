      SUBROUTINE CONSN5(I,NDSDE,IMAX,JMAX,NO5S,NREFS,NREFA,L5)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : REMPLIR NOP5 ( QUACOO )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  I     : NUMERO DU PREMIER SOMMET DE L ELEMENT
C  NREFS : REFERENCE DES SOMMETS DES LIGNES DU CONTOUR
C  NREFA : REFERENCE DES ARETES DES LIGNES DU CONTOUR
C  OUT :
C  ---
C  NO5S  : REMPLI
C  L5    : SA LONGUEUR
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PL GEORGE     . INRIA . 1983 .
C  ...................................................................
      DIMENSION NO5S(*),NREFS(*),NREFA(*)
      L5 = 17
      DO 1 J=1,L5
         NO5S(J) = 0
    1 CONTINUE
C
      NO5S( 1  ) = 4
      NO5S( 2  ) = 9
      NO5S( 3  ) = NDSDE
      NO5S( 4  ) = 4
C
      NO5S( 5  ) = I
      NO5S( 6  ) = I + JMAX
      NO5S( 7  ) = I + JMAX + 1
      NO5S( 8  ) = I + 1
C
      NO5S( 9  ) = 2
C
      K1 = MOD(I,JMAX)
      K2 = K1 + 1
      L1 = ( I - K1 ) / JMAX + 1
      L2 = L1 + 1
C
      IF ( L1 .EQ. 1 ) THEN
         KDEC = 2* ( JMAX +IMAX - 1 )
         KK1  = K1
         IF(K1.EQ.1 ) KK1 = KDEC - 1
         NO5S( 13 ) = NREFA( KDEC - K2 )
         NO5S( 14 ) = NREFS( KDEC - KK1 )
         NO5S( 17 ) = NREFS( KDEC - K2 )
      END IF
      IF ( L2 .EQ. IMAX ) THEN
         KDEC = IMAX - 1
         NO5S( 11 ) = NREFA( KDEC + K1 )
         NO5S( 15 ) = NREFS( KDEC + K1 )
         NO5S( 16 ) = NREFS( KDEC + K2 )
      END IF
      IF ( K1 .EQ. 1 ) THEN
         NO5S( 10 ) = NREFA( L1 )
         NO5S( 14 ) = NREFS( L1 )
         NO5S( 15 ) = NREFS( L2 )
      END IF
      IF ( K2 .EQ. JMAX ) THEN
         KDEC = IMAX + IMAX + JMAX - 1
         NO5S( 12 ) = NREFA( KDEC - L2 )
         NO5S( 16 ) = NREFS( KDEC - L2 )
         NO5S( 17 ) = NREFS( KDEC - L1 )
      END IF
      END
