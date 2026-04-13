      SUBROUTINE PONOEU(NCGE,NOPO,COOR4,XREF,YREF,XELM,YELM)
C ********************************************************************
C BUT : DETERMINER LES COORDONNEES D'UN NOEUD SUR UN ELEMENT
C       COURANT CONNAISSANT CES COORDONNEES SUR L'ELEMENT
C       (XREF,YREF) DE REFERENE UNITE
C ********************************************************************
C LIMITATION AU CAS NCGE = 3, 4
C ********************************************************************
C EN ENTREE :
C ----------
C             IPOIN :NUMERO DES POINTS
C             COOR4 : COORDONNEES DES POINTS
C             XREF ,YREF: COORDONNEES DU NOEUD SUR L'ELEMENT UNITE
C             NUMLOC: NUMERO LOCAL DU NOEUD
C EN SORTIE :
C ----------
C             XELM,YELM: COORDONEES DU NOEUD SUR L'ELEMENT COURANT
C ********************************************************************
C      B. MULLER NOVEMBRE 1987 INRIA
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION NOPO(*),COOR4(*)
  100 FORMAT('  %% ERREUR PONOEU : NCGE = ',I3,' CAS NON TRAITE')
      IF (NCGE .EQ. 4) THEN
C    FORMULE UTILISEE
C    VNOE = SOM1 +(SOM2-SOM1)*XREF+(SOM4-SOM1)*YREF +(SOM3-SOM2-SOM4+
C           SOM1)*XREF*YREF
           I1 = 2*NOPO(1)
           I2 = 2*NOPO(2)
           I3 = 2*NOPO(3)
           I4 = 2*NOPO(4)
           XELM = COOR4(I1-1) + (COOR4(I2-1) - COOR4(I1-1))
     +         *XREF+(COOR4(I4-1) - COOR4(I1-1))*YREF +
     +         (COOR4(I3-1)-COOR4(I2-1)-COOR4(I4-1)+
     +         COOR4(I1-1))*XREF*YREF
           YELM = COOR4(I1) + (COOR4(I2) - COOR4(I1))
     +          *XREF+(COOR4(I4) - COOR4(I1))*YREF +
     +          (COOR4(I3)-COOR4(I2)-COOR4(I4)+
     +          COOR4(I1))*XREF*YREF
       ELSE IF (NCGE .EQ. 3) THEN
           I1 = 2*NOPO(1)
           I2 = 2*NOPO(2)
           I3 = 2*NOPO(3)
           XELM = COOR4(I1-1) + (COOR4(I2-1) - COOR4(I1-1))
     +     *XREF+(COOR4(I3-1) - COOR4(I1-1))*YREF
           YELM = COOR4(I1) + (COOR4(I2) - COOR4(I1))
     +      *XREF+(COOR4(I3) - COOR4(I1))*YREF
       ELSE
           IMPRIM = IINFO('I')
           WRITE(IMPRIM,100)
           CALL ARRET(100)
       ENDIF
       END
