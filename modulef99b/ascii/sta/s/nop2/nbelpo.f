      SUBROUTINE NBELPO(M,IANOP2,IANOP4,IANOP5,NP,NELEM,NPT,NPEL)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : POUR CHAQUE POINT DU MAILLAGE, TROUVER LE NOMBRE D'ELEMENTS
C ---   AUXQUELS IL APPARTIENT ET POUR CHAQUE ELEMENT, DONNER LES
C       NUMEROS DE SES POINTS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D'ENTREE :
C -------------------
C M      : SUPER TABLEAU
C IANOP5 : ADRESSE DANS M DU TABLEAU NOP5
C NP     : NOMBRE DE POINTS DU MAILLAGE
C NELEM  : NOMBRE D'ELEMENTS DU MAILLAGE
C PARAMETRES DE SORTIE :
C --------------------
C NPT  : TABLEAU DES POINTS :
C        SI I EST LE NUMERO D'UN POINT, ON A
C        NPT(I) = NOMBRE D'ELEMENTS AUXQUELS APPARTIENT CE POINT
C NPEL : TABLEAU DES ELEMENTS :
C        SI NO EST LE NUMERO D'UN ELEMENT, ON A
C        NPEL(1,NO) = NUMERO DU TYPE D'ELEMENT
C                     ( 3 : TRIANGLE   4 : QUADRANGLE )
C        NPEL(J+1,NO) = NUMERO DU J-IEME POINT DE NO POUR J=1,--,4
C            ( NPEL(5,NO) = 0 SI L'ELEMENT EST UN TRIANGLE )
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR  :  NGUYEN SYLVIA        SIMULOG        (07/84)
C ...................................................................
      DIMENSION M(*),NPT(NP),NPEL(5,NELEM),NONO(20),NOPOI(8),COORP(24),
     +          NREF(27)
C
      INOP5 = IANOP5
      CALL AZEROI(1,1,NP,NPT)
      CALL AZEROI(1,5,NELEM,NPEL)
      DO 200 I=1,NELEM
         CALL CLNOPO(M,M,IANOP2,IANOP4,INOP5,NCGE,NDSDE,NNO,NONO,
     +               NPO,NOPOI,COORP,NREF)
         DO 100 J=1,NPO
            NPT(NOPOI(J)) = NPT(NOPOI(J))+1
            NPEL(1,I) = NCGE
            NPEL(J+1,I) = NOPOI(J)
  100    CONTINUE
  200 CONTINUE
      END
