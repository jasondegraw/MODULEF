      SUBROUTINE COMNO5(NO5E,NCOPNP,NO5S,L5S)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  SP COMNO5  : COMPRESSER LES NUMEROS DE REFERENCE DE NOP5 :
C  ---------    METTRE A JOUR NMAE , INING ET L5S
C  IN    :
C  --
C  NO5E   : NOP5 DE L ELEMENT CONSIDERE
C  NCOPNP : 1 SI NOEUD = POINT , 0 SINON
C  OUT   :
C  ---
C  NO5S   : NOP5 APRES COMPRESSION EVENTUELLE
C  L5S    : SA NOUVELLE LONGUEUR
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PL GEORGE  . F HECHT  .     INRIA 83
C  ...................................................................
      DIMENSION NO5E(*),NO5S(*)
      IF ( NCOPNP .EQ. 0 ) THEN
         NNO  = NO5E(4)
         NNO1 = NNO + 1
                           ELSE
         NNO  = 0
         NNO1 = 0
      END IF
      NBPOIN = NO5E(4+NNO)
      NCGE   = NO5E(1)
      NMAE   = NO5E(2)
      L5S    = NMAE + 4 + NBPOIN  + NNO1
      CALL TRTATA(NO5E,NO5S,L5S)
      IF ( NMAE .EQ. 0 ) RETURN
C
      IA    = 5 + NBPOIN + NNO1
      INING = NO5S(IA)
      IF ( INING .EQ. 1 ) THEN
         NBFAC = NBFACE(NCGE)
         DO 1 J=1,NBFAC
            IF ( NO5S( IA + J ) .NE. 0 ) RETURN
    1    CONTINUE
C    GAGNE
         INING = 2
         L5S   = L5S - NBFAC
         DO 2 J=IA+1,L5S
            NO5S(J) = NO5S(J+NBFAC)
    2    CONTINUE
      END IF
      IF ( INING .EQ. 2 ) THEN
         NBARE = NBARET(NCGE)
         DO 3 J=1,NBARE
            IF ( NO5S( IA + J ) .NE. 0 ) GO TO 6
    3    CONTINUE
C    GAGNE
         INING = 3
         L5S   = L5S - NBARE
         DO 4 J=IA+1,L5S
            NO5S(J) = NO5S(J+NBARE)
    4    CONTINUE
      END IF
      IF ( INING .EQ. 3 ) THEN
         DO 5 J=1,NBPOIN
            IF ( NO5S( IA + J ) .NE. 0 ) GO TO 6
    5    CONTINUE
C    GAGNE
         L5S = L5S - 1 - NBPOIN
      END IF
    6 CONTINUE
      NMAE     = L5S - IA + 1
      IF ( NMAE .EQ. 1 ) NMAE = 0
      NO5S(2)  = NMAE
      NO5S(IA) = INING
      END
