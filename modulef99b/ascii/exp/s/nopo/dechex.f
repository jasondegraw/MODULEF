      SUBROUTINE DECHEX(IEL,MAT,N1,N2,N3,NDSDE,REFPO,REFAR,REFFA,NCGEL,
     +                  ELEM,XYZG,NE)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : ENUMERER LES N1+1*N2+1*N3+1 SOUS PENTAEDRES 
C           (SP DE COLIB2 1989)
C     ---
C     IN : IEL    : NUMERO DU SUPER ELEMENT
C     --   MAT    : MATRICE LES NUMEROS DES SOMMETS
C          N1,2,3 : NOMBRE DE POINTS ( HORS EXTREMITES ) PAR ARETE
C          NDSDE,REFPO,REFAR,REFFA : S-D ET REFERENCE
C     OUT :
C     ---  ELEM   : LES ELEMENTS
C                   1 A 8  : LES SOMMETS
C                   9      : NDSDE
C                   10      : INING
C                   11 A 36 : REFERENCE SELON INING ( CF DOC 2 )
C          NE     : NOMBRE D'ELEMENTS
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G INRIA 1988
C     .................................................................
      INTEGER MAT(1:3,0:N1+1,0:N2+1,0:N3+1),ELEM(36,*),NCGEL(*)
      INTEGER REFPO(*),REFAR(*),REFFA(*)
      INTEGER PROV(8,2)
      REAL    XYZG(3,*)
C
C     ------   COUCHE DIRECTE :
C
      NEOLD = NE
      DO 1 K=0,N3
         DO 1 J=0,N2
            DO 1 I=0,N1
               IP1 = I + 1
               JP1 = J + 1
               KP1 = K + 1
               NE = NE + 1
               NCGEL(NE)  = 7
               ELEM(1,NE) = MAT(1,I  ,J  ,K  )
               PROV(1,1)  = MAT(2,I  ,J  ,K  )
               PROV(1,2)  = MAT(3,I  ,J  ,K  )
               ELEM(2,NE) = MAT(1,IP1,J  ,K  )
               PROV(2,1)  = MAT(2,IP1,J  ,K  )
               PROV(2,2)  = MAT(3,IP1,J  ,K  )
               ELEM(3,NE) = MAT(1,IP1,JP1,K  )
               PROV(3,1)  = MAT(2,IP1,JP1,K  )
               PROV(3,2)  = MAT(3,IP1,JP1,K  )
               ELEM(4,NE) = MAT(1,I  ,JP1,K  )
               PROV(4,1)  = MAT(2,I  ,JP1,K  )
               PROV(4,2)  = MAT(3,I  ,JP1,K  )
               ELEM(5,NE) = MAT(1,I  ,J  ,KP1)
               PROV(5,1)  = MAT(2,I  ,J  ,KP1)
               PROV(5,2)  = MAT(3,I  ,J  ,KP1)
               ELEM(6,NE) = MAT(1,IP1,J  ,KP1)
               PROV(6,1)  = MAT(2,IP1,J  ,KP1)
               PROV(6,2)  = MAT(3,IP1,J  ,KP1)
               ELEM(7,NE) = MAT(1,IP1,JP1,KP1)
               PROV(7,1)  = MAT(2,IP1,JP1,KP1)
               PROV(7,2)  = MAT(3,IP1,JP1,KP1)
               ELEM(8,NE) = MAT(1,I  ,JP1,KP1)
               PROV(8,1)  = MAT(2,I  ,JP1,KP1)
               PROV(8,2)  = MAT(3,I  ,JP1,KP1)
               CALL REFHEX(ELEM,NE,PROV,REFPO,REFAR,REFFA)
               CALL VERVOL(ELEM,NE,NCGEL(NE),XYZG,INV)
    1 CONTINUE
C     ------   LE NUMERO DE SOUS-DOMAINE   ------
      DO 10 I=NEOLD + 1,NE
         ELEM(9,I) = NDSDE
   10 CONTINUE
      END
