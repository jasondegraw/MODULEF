      SUBROUTINE DECTRI(IEL,MAT,N1,NDSDE,REFPO,REFAR,REFFA,NCGEL,
     +                  ELEM,XYZG,NDIMES,NE)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : ENUMERER LES N1+1**2 SOUS TRIANGLES (SP DE COLIB2 1989)
C     ---
C     IN : IEL    : NUMERO DU SUPER ELEMENT
C     --   MAT    : MATRICE LES NUMEROS DES SOMMETS
C          N1     : NOMBRE DE POINTS ( HORS EXTREMITES ) PAR ARETE
C                   DE TRIANGLE
C          NDSDE,REFPO,REFAR,REFFA : S-D ET REFERENCE
C     OUT :
C     ---  ELEM   : LES ELEMENTS
C                   1 A 3  : LES SOMMETS
C                   9      : NDSDE
C                   10      : INING
C                   11 A 36 : REFERENCE SELON INING ( CF DOC 2 )
C          NE     : NOMBRE D'ELEMENTS
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G INRIA 1988
C     .................................................................
      INTEGER MAT(1:3,0:N1+1,0:N1+1),ELEM(36,*),NCGEL(*)
      INTEGER REFPO(*),REFAR(*),REFFA(*)
      INTEGER PROV(3,2)
      REAL    XYZG(3,*)
C
C     ------   COUCHE DIRECTE :
C
      NEOLD = NE
         DO 1 J=0,N1
            DO 1 I=0,N1-J
               NE = NE + 1
               NCGEL(NE)  = 3
               ELEM(1,NE) = MAT(1,I  ,J  )
               PROV(1,1)  = MAT(2,I  ,J  )
               PROV(1,2)  = MAT(3,I  ,J  )
               ELEM(2,NE) = MAT(1,I+1,J  )
               PROV(2,1)  = MAT(2,I+1,J  )
               PROV(2,2)  = MAT(3,I+1,J  )
               ELEM(3,NE) = MAT(1,I  ,J+1)
               PROV(3,1)  = MAT(2,I  ,J+1)
               PROV(3,2)  = MAT(3,I  ,J+1)
               CALL REFTRI(ELEM,NE,PROV,REFPO,REFAR,REFFA)
               IF ( NDIMES .EQ. 2 ) THEN
                  CALL VERVOL(ELEM,NE,NCGEL(NE),XYZG,INV)
               END IF
    1 CONTINUE
C
C     ------   COUCHE INVERSEE :
C
         DO 2 J=0,N1-1
            DO 2 I=0,N1-1-J
               NE = NE  + 1
               NCGEL(NE)  = 3
               ELEM(1,NE) = MAT(1,I+1,J  )
               PROV(1,1)  = MAT(2,I+1,J  )
               PROV(1,2)  = MAT(3,I+1,J  )
               ELEM(2,NE) = MAT(1,I+1,J+1)
               PROV(2,1)  = MAT(2,I+1,J+1)
               PROV(2,2)  = MAT(3,I+1,J+1)
               ELEM(3,NE) = MAT(1,I  ,J+1)
               PROV(3,1)  = MAT(2,I  ,J+1)
               PROV(3,2)  = MAT(3,I  ,J+1)
               CALL REFTRI(ELEM,NE,PROV,REFPO,REFAR,REFFA)
               CALL VERVOL(ELEM,NE,NCGEL(NE),XYZG,INV)
    2 CONTINUE
C     ------   LE NUMERO DE SOUS-DOMAINE   ------
      DO 10 I=NEOLD + 1,NE
         ELEM(9,I) = NDSDE
   10 CONTINUE
      END
