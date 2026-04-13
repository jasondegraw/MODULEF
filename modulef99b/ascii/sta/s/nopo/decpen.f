      SUBROUTINE DECPEN(IEL,MAT,N1,N2,NDSDE,REFPO,REFAR,REFFA,NCGEL,
     +                  ELEM,XYZG,NE)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : ENUMERER LES N1+1**2*N2 SOUS PENTAEDRES (SP DE COLIB2 1989)
C     ---
C     IN : IEL    : NUMERO DU SUPER ELEMENT
C     --   MAT    : MATRICE LES NUMEROS DES SOMMETS
C          N1     : NOMBRE DE POINTS ( HORS EXTREMITES ) PAR ARETE
C                   DE TRIANGLE
C          N2     : IDEM POUR LES ARETES DE QUADRANGLES NON COMMUNES
C          NDSDE,REFPO,REFAR,REFFA : S-D ET REFERENCE
C     OUT :
C     ---  ELEM   : LES ELEMENTS
C                   1 A 6  : LES SOMMETS
C                   9      : NDSDE
C                   10      : INING
C                   11 A 36 : REFERENCE SELON INING ( CF DOC 2 )
C          NE     : NOMBRE D'ELEMENTS
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G INRIA 1988
C     .................................................................
      INTEGER MAT(1:3,0:N1+1,0:N1+1,0:N2+1),ELEM(36,*),NCGEL(*)
      INTEGER REFPO(*),REFAR(*),REFFA(*)
      INTEGER PROV(6,2)
      REAL    XYZG(3,*)
C
C     ------   COUCHE DIRECTE :
C
      NEOLD = NE
      DO 1 K=0,N2
         DO 1 J=0,N1
            DO 1 I=0,N1-J
               NE = NE + 1
               NCGEL(NE)  = 6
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
               ELEM(5,NE) = MAT(1,I+1,J  ,K+1)
               PROV(5,1)  = MAT(2,I+1,J  ,K+1)
               PROV(5,2)  = MAT(3,I+1,J  ,K+1)
               ELEM(6,NE) = MAT(1,I  ,J+1,K+1)
               PROV(6,1)  = MAT(2,I  ,J+1,K+1)
               PROV(6,2)  = MAT(3,I  ,J+1,K+1)
               CALL REFPEN(ELEM,NE,PROV,REFPO,REFAR,REFFA)
               CALL VERVOL(ELEM,NE,NCGEL(NE),XYZG,INV)
    1 CONTINUE
C
C     ------   COUCHE INVERSEE :
C
      DO 2 K=0,N2
         DO 2 J=0,N1-1
            DO 2 I=0,N1-1-J
               NE = NE  + 1
               NCGEL(NE)  = 6
               ELEM(1,NE) = MAT(1,I+1,J  ,K  )
               PROV(1,1)  = MAT(2,I+1,J  ,K  )
               PROV(1,2)  = MAT(3,I+1,J  ,K  )
               ELEM(2,NE) = MAT(1,I+1,J+1,K  )
               PROV(2,1)  = MAT(2,I+1,J+1,K  )
               PROV(2,2)  = MAT(3,I+1,J+1,K  )
               ELEM(3,NE) = MAT(1,I  ,J+1,K  )
               PROV(3,1)  = MAT(2,I  ,J+1,K  )
               PROV(3,2)  = MAT(3,I  ,J+1,K  )
               ELEM(4,NE) = MAT(1,I+1,J  ,K+1)
               PROV(4,1)  = MAT(2,I+1,J  ,K+1)
               PROV(4,2)  = MAT(3,I+1,J  ,K+1)
               ELEM(5,NE) = MAT(1,I+1,J+1,K+1)
               PROV(5,1)  = MAT(2,I+1,J+1,K+1)
               PROV(5,2)  = MAT(3,I+1,J+1,K+1)
               ELEM(6,NE) = MAT(1,I  ,J+1,K+1)
               PROV(6,1)  = MAT(2,I  ,J+1,K+1)
               PROV(6,2)  = MAT(3,I  ,J+1,K+1)
               CALL REFPEN(ELEM,NE,PROV,REFPO,REFAR,REFFA)
               CALL VERVOL(ELEM,NE,NCGEL(NE),XYZG,INV)
    2 CONTINUE
C     ------   LE NUMERO DE SOUS-DOMAINE   ------
      DO 10 I=NEOLD + 1,NE
         ELEM(9,I) = NDSDE
   10 CONTINUE
      END
