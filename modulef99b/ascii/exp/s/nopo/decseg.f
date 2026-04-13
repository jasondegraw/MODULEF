      SUBROUTINE DECSEG(IEL,MAT,N1,NDSDE,REFPO,REFAR,NCGEL,
     +                  ELEM,XYZG,NE)
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : ENUMERER LES N1+1 SOUS SEGMENTS (SP DE COLIB2 1989)
C     ---
C     IN : IEL    : NUMERO DU SUPER ELEMENT
C     --   MAT    : MATRICE LES NUMEROS DES SOMMETS
C          N1     : NOMBRE DE POINTS ( HORS EXTREMITES ) PAR ARETE
C          NDSDE,REFPO,REFAR : S-D ET REFERENCE
C     OUT :
C     ---  ELEM   : LES ELEMENTS
C                   1 A 2  : LES SOMMETS
C                   9      : NDSDE
C                   10      : INING
C                   11 A 36 : REFERENCE SELON INING ( CF DOC 2 )
C          NE     : NOMBRE D'ELEMENTS
C     +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL. G INRIA 1988
C     .................................................................
      INTEGER MAT(1:3,0:N1+1),ELEM(36,*),NCGEL(*)
      INTEGER REFPO(*),REFAR(*)
      INTEGER PROV(2,2)
      REAL    XYZG(3,*)
C
C     ------   COUCHE DIRECTE :
C
      NEOLD = NE
      DO 1 I=0,N1
         NE = NE + 1
         NCGEL(NE)  = 2
         ELEM(1,NE) = MAT(1,I  )
         PROV(1,1)  = MAT(2,I  )
         PROV(1,2)  = MAT(3,I  )
         ELEM(2,NE) = MAT(1,I+1)
         PROV(2,1)  = MAT(2,I+1)
         PROV(2,2)  = MAT(3,I+1)
         CALL REFSEG(ELEM,NE,PROV,REFPO,REFAR)
    1 CONTINUE
C     ------   LE NUMERO DE SOUS-DOMAINE   ------
      DO 10 I=NEOLD + 1,NE
         ELEM(9,I) = NDSDE
   10 CONTINUE
      END
