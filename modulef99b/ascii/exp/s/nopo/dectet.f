      SUBROUTINE DECTET(IEL,MAT,N,NDSDE,REFPO,REFAR,REFFA,NCGEL,ELEM,
     +                  XYZG,NE)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : ENUMERER LES N+1**3 SOUS TETRAEDRES  ( SP DE COLIB2 1989)
C     ---
C     IN : IEL    : NUMERO DU SUPER ELEMENT
C     --   MAT    : MATRICE LES NUMEROS DES SOMMETS
C          N      : NOMBRE DE POINTS ( HORS EXTREMITES ) PAR ARETE
C          NDSDE,REFPO,REFAR,REFFA : S-D ET REFERENCE
C     OUT :
C     ---  ELEM   : LES ELEMENTS
C                   1 A 4  : LES SOMMETS
C                   9      : NDSDE
C                   10      : INING
C                   11 A 36 : REFERENCE SELON INING ( CF DOC 2 )
C          NE     : NOMBRE D'ELEMENTS
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G INRIA 1988
C     .................................................................
      INTEGER MAT(1:3,0:N+1,0:N+1,0:N+1),ELEM(36,*),NCGEL(*)
      INTEGER REFPO(*),REFAR(*),REFFA(*)
      INTEGER PROV(4,2)
      REAL    XYZG(3,*)
C
C     ------   COUCHE DIRECTE : ( CF DECPEN OU DECTRI )
C
      NEOLD = NE
      DO 1 K=0,N
         DO 1 J=0,N-K-1
            DO 1 I=0,N-K-J-1
               NE = NE + 1
               NCGEL(NE)  = 5
               ELEM(1,NE) = MAT(1,I  ,J  ,K  )
               PROV(1,1)  = MAT(2,I  ,J  ,K  )
               PROV(1,2)  = MAT(3,I  ,J  ,K  )
               ELEM(2,NE) = MAT(1,I+1,J  ,K  )
               PROV(2,1)  = MAT(2,I+1,J  ,K  )
               PROV(2,2)  = MAT(3,I+1,J  ,K  )
               ELEM(3,NE) = MAT(1,I  ,J+1,K  )
               PROV(3,1)  = MAT(2,I  ,J+1,K  )
               PROV(3,2)  = MAT(3,I  ,J+1,K  )
               ELEM(4,NE) = MAT(1,I  ,J  ,K+1)
               PROV(4,1) = MAT(2,I  ,J  ,K+1)
               PROV(4,2) = MAT(3,I  ,J  ,K+1)
               CALL REFTET(ELEM,NE,PROV,REFPO,REFAR,REFFA)
               CALL VERVOL(ELEM,NE,NCGEL(NE),XYZG,INV)
               NE = NE + 1
               NCGEL(NE)  = 5
               ELEM(1,NE) = MAT(1,I  ,J  ,K+1)
               PROV(1,1)  = MAT(2,I  ,J  ,K+1)
               PROV(1,2)  = MAT(3,I  ,J  ,K+1)
               ELEM(2,NE) = MAT(1,I  ,J+1,K+1)
               PROV(2,1)  = MAT(2,I  ,J+1,K+1)
               PROV(2,2)  = MAT(3,I  ,J+1,K+1)
               ELEM(3,NE) = MAT(1,I+1,J  ,K+1)
               PROV(3,1)  = MAT(2,I+1,J  ,K+1)
               PROV(3,2)  = MAT(3,I+1,J  ,K+1)
               ELEM(4,NE) = MAT(1,I+1,J  ,K  )
               PROV(4,1)  = MAT(2,I+1,J  ,K  )
               PROV(4,2)  = MAT(3,I+1,J  ,K  )
               CALL REFTET(ELEM,NE,PROV,REFPO,REFAR,REFFA)
               CALL VERVOL(ELEM,NE,NCGEL(NE),XYZG,INV)
               NE = NE + 1
               NCGEL(NE)  = 5
               ELEM(1,NE) = MAT(1,I+1,J  ,K  )
               PROV(1,1)  = MAT(2,I+1,J  ,K  )
               PROV(1,2)  = MAT(3,I+1,J  ,K  )
               ELEM(2,NE) = MAT(1,I  ,J+1,K+1)
               PROV(2,1)  = MAT(2,I  ,J+1,K+1)
               PROV(2,2)  = MAT(3,I  ,J+1,K+1)
               ELEM(3,NE) = MAT(1,I  ,J+1,K  )
               PROV(3,1)  = MAT(2,I  ,J+1,K  )
               PROV(3,2)  = MAT(3,I  ,J+1,K  )
               ELEM(4,NE) = MAT(1,I  ,J  ,K+1)
               PROV(4,1)  = MAT(2,I  ,J  ,K+1)
               PROV(4,2)  = MAT(3,I  ,J  ,K+1)
               CALL REFTET(ELEM,NE,PROV,REFPO,REFAR,REFFA)
               CALL VERVOL(ELEM,NE,NCGEL(NE),XYZG,INV)
    1 CONTINUE
C
C     ------   COUCHE INVERSEE : ( CF DECPEN OU DECTRI )
C
      DO 2 K=0,N
         DO 2 J=0,N-K-2
            DO 2 I=0,N-K-2-J
               NE = NE + 1
               NCGEL(NE)  = 5
               ELEM(1,NE) = MAT(1,I  ,J+1,K+1)
               PROV(1,1)  = MAT(2,I  ,J+1,K+1)
               PROV(1,2)  = MAT(3,I  ,J+1,K+1)
               ELEM(2,NE) = MAT(1,I+1,J+1,K  )
               PROV(2,1)  = MAT(2,I+1,J+1,K  )
               PROV(2,2)  = MAT(3,I+1,J+1,K  )
               ELEM(3,NE) = MAT(1,I+1,J+1,K+1)
               PROV(3,1)  = MAT(2,I+1,J+1,K+1)
               PROV(3,2)  = MAT(3,I+1,J+1,K+1)
               ELEM(4,NE) = MAT(1,I+1,J  ,K+1)
               PROV(4,1)  = MAT(2,I+1,J  ,K+1)
               PROV(4,2)  = MAT(3,I+1,J  ,K+1)
               CALL REFTET(ELEM,NE,PROV,REFPO,REFAR,REFFA)
               CALL VERVOL(ELEM,NE,NCGEL(NE),XYZG,INV)
               NE = NE  + 1
               NCGEL(NE)  = 5
               ELEM(1,NE) = MAT(1,I+1,J  ,K  )
               PROV(1,1)  = MAT(2,I+1,J  ,K  )
               PROV(1,2)  = MAT(3,I+1,J  ,K  )
               ELEM(2,NE) = MAT(1,I+1,J+1,K  )
               PROV(2,1)  = MAT(2,I+1,J+1,K  )
               PROV(2,2)  = MAT(3,I+1,J+1,K  )
               ELEM(3,NE) = MAT(1,I  ,J+1,K  )
               PROV(3,1)  = MAT(2,I  ,J+1,K  )
               PROV(3,2)  = MAT(3,I  ,J+1,K  )
               ELEM(4,NE) = MAT(1,I  ,J+1,K+1)
               PROV(4,1)  = MAT(2,I  ,J+1,K+1)
               PROV(4,2)  = MAT(3,I  ,J+1,K+1)
               CALL REFTET(ELEM,NE,PROV,REFPO,REFAR,REFFA)
               CALL VERVOL(ELEM,NE,NCGEL(NE),XYZG,INV)
               NE = NE + 1
               NCGEL(NE)  = 5
               ELEM(1,NE) = MAT(1,I+1,J  ,K  )
               PROV(1,1)  = MAT(2,I+1,J  ,K  )
               PROV(1,2)  = MAT(3,I+1,J  ,K  )
               ELEM(2,NE) = MAT(1,I  ,J+1,K+1)
               PROV(2,1)  = MAT(2,I  ,J+1,K+1)
               PROV(2,2)  = MAT(3,I  ,J+1,K+1)
               ELEM(3,NE) = MAT(1,I+1,J  ,K+1)
               PROV(3,1)  = MAT(2,I+1,J  ,K+1)
               PROV(3,2)  = MAT(3,I+1,J  ,K+1)
               ELEM(4,NE) = MAT(1,I+1,J+1,K  )
               PROV(4,1)  = MAT(2,I+1,J+1,K  )
               PROV(4,2)  = MAT(3,I+1,J+1,K  )
               CALL REFTET(ELEM,NE,PROV,REFPO,REFAR,REFFA)
               CALL VERVOL(ELEM,NE,NCGEL(NE),XYZG,INV)
    2 CONTINUE
C
C     ------    LES COINS :
C
      DO 3 K=0,N
         I = N - K
         DO 3 J=0,N-K
            NE = NE + 1
            NCGEL(NE)  = 5
            ELEM(1,NE) = MAT(1,I  ,J  ,K  )
            PROV(1,1)  = MAT(2,I  ,J  ,K  )
            PROV(1,2)  = MAT(3,I  ,J  ,K  )
            ELEM(2,NE) = MAT(1,I+1,J  ,K  )
            PROV(2,1)  = MAT(2,I+1,J  ,K  )
            PROV(2,2)  = MAT(3,I+1,J  ,K  )
            ELEM(3,NE) = MAT(1,I  ,J+1,K  )
            PROV(3,1)  = MAT(2,I  ,J+1,K  )
            PROV(3,2)  = MAT(3,I  ,J+1,K  )
            ELEM(4,NE) = MAT(1,I  ,J  ,K+1)
            PROV(4,1)  = MAT(2,I  ,J  ,K+1)
            PROV(4,2)  = MAT(3,I  ,J  ,K+1)
            CALL REFTET(ELEM,NE,PROV,REFPO,REFAR,REFFA)
            CALL VERVOL(ELEM,NE,NCGEL(NE),XYZG,INV)
            I = I - 1
    3 CONTINUE
C
C    ------   LES INTERCOINS :
C
      DO 4 K=0,N
         I = N - K - 1
         DO 4 J=0,N-1-K
            NE = NE + 1
            NCGEL(NE)  = 5
            ELEM(1,NE) = MAT(1,I+1,J  ,K  )
            PROV(1,1)  = MAT(2,I+1,J  ,K  )
            PROV(1,2)  = MAT(3,I+1,J  ,K  )
            ELEM(2,NE) = MAT(1,I  ,J+1,K+1)
            PROV(2,1)  = MAT(2,I  ,J+1,K+1)
            PROV(2,2)  = MAT(3,I  ,J+1,K+1)
            ELEM(3,NE) = MAT(1,I+1,J  ,K+1)
            PROV(3,1)  = MAT(2,I+1,J  ,K+1)
            PROV(3,2)  = MAT(3,I+1,J  ,K+1)
            ELEM(4,NE) = MAT(1,I+1,J+1,K  )
            PROV(4,1)  = MAT(2,I+1,J+1,K  )
            PROV(4,2)  = MAT(3,I+1,J+1,K  )
            CALL REFTET(ELEM,NE,PROV,REFPO,REFAR,REFFA)
            CALL VERVOL(ELEM,NE,NCGEL(NE),XYZG,INV)
            NE = NE + 1
            NCGEL(NE)  = 5
            ELEM(1,NE) = MAT(1,I+1,J  ,K  )
            PROV(1,1)  = MAT(2,I+1,J  ,K  )
            PROV(1,2)  = MAT(3,I+1,J  ,K  )
            ELEM(2,NE) = MAT(1,I  ,J+1,K  )
            PROV(2,1)  = MAT(2,I  ,J+1,K  )
            PROV(2,2)  = MAT(3,I  ,J+1,K  )
            ELEM(3,NE) = MAT(1,I  ,J+1,K+1)
            PROV(3,1)  = MAT(2,I  ,J+1,K+1)
            PROV(3,2)  = MAT(3,I  ,J+1,K+1)
            ELEM(4,NE) = MAT(1,I+1,J+1,K  )
            PROV(4,1)  = MAT(2,I+1,J+1,K  )
            PROV(4,2)  = MAT(3,I+1,J+1,K  )
            CALL REFTET(ELEM,NE,PROV,REFPO,REFAR,REFFA)
            CALL VERVOL(ELEM,NE,NCGEL(NE),XYZG,INV)
            I = I - 1
    4 CONTINUE
C     ------   LE NUMERO DE SOUS-DOMAINE   ------
      DO 10 I=NEOLD + 1,NE
         ELEM(9,I) = NDSDE
   10 CONTINUE
      END
