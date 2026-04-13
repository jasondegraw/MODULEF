      SUBROUTINE NUFR(NARET,NA,NUME,NP,NPT,NPFIX,NBFIX)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DETERMINER SI UN POINT APPARTIENT A LA FRONTIERE OU NON
C ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D'ENTREE :
C -------------------
C NARET : TABLEAU DES ARETES (IPNA,NS2)
C         IPNA : POINTEUR DE L'ARETE SUIVANTE AYANT LE MEME PLUS
C                PETIT SOMMET
C         NS2 < 0 SI L'ARETE EST INTERNE
C             > 0 SI L'ARETE EST FRONTIERE
C NA    : NOMBRE D'ARETES
C NUME  : TABLEAU DES POINTEURS SUR LES SOMMETS
C         NUME(I) = NUMERO DE LA 1ERE ARETE AYANT I POUR PLUS
C                   PETIT SOMMET
C NP    : NOMBRE DE POINTS DU MAILLAGE
C NPT   : TABLEAU DES POINTS
C PARAMETRES DE SORTIE :
C --------------------
C NPT  : TABLEAU DES POINTS MODIFIE AINSI :
C        SI I EST LE NUMERO D'UN POINT DE LA FRONTIERE, ON A
C        NPT(I) = 0 , IDEM POUR CEUX DU TABLEAU NPFIX
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR  :  NGUYEN SYLVIA        SIMULOG        (07/84)
C ...................................................................
      DIMENSION NARET(2,NA),NUME(NP),NPT(NP),NPFIX(*)
   25 FORMAT(' SP NUFR : LISTE DES POINTS DE LA FRONTIERE :')
   30 FORMAT(8X,I6)
      IMPRIM = IINFO('IMPRIMANTE')
      IMPRE  = IINFO('BAVARD')
C
      DO 500 NS1=1,NP
         NOA = NUME(NS1)
  400    IF ( NOA .NE. 0 ) THEN
            NS2 = NARET(2,NOA)
            IF ( NS2 .GT. 0 ) THEN
               NPT(NS1) = 0
               NPT(NS2) = 0
            END IF
            NOA = NARET(1,NOA)
            GO TO 400
         END IF
  500 CONTINUE
      IF ( NBFIX .GT. 0 ) THEN
         DO 600 J=1,NBFIX
            NPT(NPFIX(J)) = 0
  600    CONTINUE
      END IF
      IF ( IMPRE .GE. 0 ) RETURN
      WRITE (IMPRIM,25)
      DO 700 I=1,NP
         IF ( NPT(I) .EQ. 0 ) WRITE (IMPRIM,30) I
  700 CONTINUE
      END
