      SUBROUTINE NUMEL(M,IANOP2,IANOP4,IANOP5,NPT,NSDEL,
     +                 NP,NELEM,LNUME,NUME)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : POUR CHAQUE POINT DU MAILLAGE, DONNER LE NUMERO DES ELEMENTS
C ---   AUXQUELS IL APPARTIENT
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D'ENTREE :
C -------------------
C M      : SUPER TABLEAU
C IANOP5 : ADRESSE DANS M DU TABLEAU NOP5
C NPT    : TABLEAU DES POINTS :
C          SI I EST LE NUMERO D'UN POINT, ON A
C          NPT(I) = NOMBRE D'ELEMENTS AUXQUELS APPARTIENT CE POINT
C NP     : NOMBRE DE POINTS DU MAILLAGE
C NELEM  : NOMBRE D'ELEMENTS DU MAILLAGE
C LNUME  : LONGUEUR DU TABLEAU NUME
C NSDEL  : TABLEAU TEMPORAIRE CONTENANT LE S.D. DES ELEMENTS
C PARAMETRES DE SORTIE :
C --------------------
C NUME : TABLEAU DES NUMEROS DES ELEMENTS RANGE DANS L'ORDRE SUIVANT :
C        NOMBRE D'ELEMENTS PUIS NUMEROS DES ELEMENTS
C NPT  : NOUVEAU TABLEAU DES POINTS :
C        SI I EST LE NUMERO D'UN POINT DU MAILLAGE, ON A
C        NPT(I) = ADRESSE DANS NUME DU NOMBRE D'ELEMENTS AUXQUELS
C                 APPARTIENT CE POINT
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR  :  NGUYEN SYLVIA        SIMULOG        (07/84)
C ...................................................................
      DIMENSION M(*),NPT(NP),NUME(LNUME),NONO(20),NOPOI(8),COORP(24),
     +          NREF(27),NSDEL(*)
   25 FORMAT(' %% ERREUR NUMEL')
      IMPRIM = IINFO('IMPRIMANTE')
C
      CALL AZEROI(1,1,LNUME,NUME)
      NUME(1) = NPT(1)
      IA = 1
      DO 100 I=1,NP-1
         NPT(I) = IA
         IA = IA+NUME(IA)+1
         NUME(IA) = NPT(I+1)
  100 CONTINUE
      NPT(NP) = IA
      INOP5 = IANOP5
      DO 200 I=1,NELEM
         CALL CLNOPO(M,M,IANOP2,IANOP4,INOP5,NCGE,NDSDE,NNO,NONO,
     +               NPO,NOPOI,COORP,NREF)
         NSDEL(I) = NDSDE
         DO 150 J=1,NPO
            IA = NPT(NOPOI(J))
            IF ( NREF(J) .NE. 0 ) THEN
               NPT(NOPOI(J)) = 0
               GO TO 150
            END IF
            DO 110 K=IA+1,IA+NUME(IA)
               IF ( NUME(K) .EQ. 0 ) THEN
                  NUME(K) = I
                  GO TO 150
               END IF
  110       CONTINUE
            WRITE (IMPRIM,25)
            STOP
  150    CONTINUE
  200 CONTINUE
C
      DO 300 I=1,NP
         IA    = NPT(I)
         IF ( IA .NE. 0 ) THEN
            NBRE  = NUME(IA)
            IEL   = NUME(IA+1)
            IELSD = NSDEL(IEL)
            DO 310 J=IA+2,IA+NBRE
               IEL    = NUME(J)
               IVALSD =  NSDEL(IEL)
               IF ( IVALSD .NE. IELSD ) NPT(I) = 0
  310       CONTINUE
         END IF
  300 CONTINUE
      END
