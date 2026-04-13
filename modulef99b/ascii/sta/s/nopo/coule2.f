      SUBROUTINE COULE2(M,NE,NOE,LVECT,NP,MARK,COL,IAN5,COR,NOP5,COU,
     &                 NCMAX,IANOP4,IANOP5,NLC,RLC,NDIM,NCOPNP)
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C  NC    : NUMERO DE LA COULEUR
C  MARK  : MARQUAGE DES ELEMENTS VOISINS POUR LA COULEUR NC
C  COU   : COMPTEUR DE LA COULEUR
C  J1    : NB D'ELEMENTS DEJA COLORIES
C  IAN5  : TABLEAU DONNANT L'ADRESSE DANS NOP5 DU TABLEAU CORRESPONDANT
C          A L'ELEMENT I
C  COR   : TABLEAU DE CORRESPONDANCE DES ANCIENS NUMEROS ET DES NOUVEAUX
C          NUMEROS DES ELEMENTS
C  NCGEI : NUMERO DE CODE DE LA GEOMETRIE DE L'ELEMENT I
C  NDSDI : NUMERO DU SOUS DOMAINE AUQUEL APPARTIENT L'ELEMENT I
C  RLC   : TABLEAU DES REFERENCES DES LIGNES OU SURFACES COURBES
C  NLC   : NOMBRE DE LIGNES OU SURFACES COURBES
C  DCI   : = 0 SI L'ELEMENT I EST DROIT
C          = 1 ...................COURBE
C  NNOI  : NOMBRE DE NOEUDS DE L'ELEMENT I
C  EN SORTIE :
C  ---------
C  NCMAX : NOMBRE DE COULEURS NECESSAIRE AU COLORIAGE DU MAILLAGE
C  COL   : TABLEAU DONNANT LA COULEUR DE CHAQUE ELEMENT
C
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION M(*),NONO(20),NOPOI(40),COORP(60),NREF(26)
      INTEGER COL(NE),IAN5(NE),MARK(NOE),COU(NCMAX+1),COR(NE),
     &        RLC(NLC),DCI,DCJ
 202  FORMAT (' ERREUR COULE2 - ELEMENTS NON COLORIES :',
     &   ' NC - NE - COU(NC+1) = ',I6,I6,I6)
 203  FORMAT (' ERREUR COULE2 : ELEMENT EN COURS',I6,I6,
     &   ' ELEMENTS COLORIES ',I6,' ELEMENTS DANS LE MAILLAGE')
 205  FORMAT (' ERREUR COULE2 : ELEMENT' ,I6, 'NON COLORIE')
 206  FORMAT (' ERREUR COULE2 : ELEMENT' ,I6, 'MAL COLORIE')
 207  FORMAT (' NOMBRE DE COULEURS UTILISEES = ',I6)
      IMPRIM = IINFO('I')
C
C INITIALISER
C -----------
      NC      = 0
      J1      = 0
      IAN5(1) = IANOP5
      IA      = 1
      DO 1 I = 1,NE-1
           CALL CLNOP5(NDIM,NCOPNP,M(IANOP5),IA,NCGEI,NDSDE,NNO,
     &                NONO,NPO,NOPOI,M(IANOP4),COORP,NREF)
           IAN5(I+1) = IA+IANOP5-1
   1  CONTINUE
C
C BOUCLE SUR LES COULEURS TANT QU'UN ELEMENT N'EST PAS COLORIE
C ------------------------------------------------------------
C
C  BOUCLE SUR LES ELEMENTS
C
      DO 12 I=1,NE
C  DEMARQUER LES NOEUDS
C
      DO 11 IS = 1,NOE
         MARK(IS)=0
 11   CONTINUE
                NCGEI   = M(IAN5(I))
                NMAEI   = M(IAN5(I)+1)
                NDSDI   = M(IAN5(I)+2)
C  ELEMENT DEJA COLORIE ?
         IF (COL(I).NE.0) GOTO 12
C                LV      = 0
                NC      = NC+1
                COL(I)  = -NC
                J1      = J1+1
                COR(I)  = J1
                LV      = 1
                DCI     = 0
C  ELEMENT COURBE ?
         IF (NMAEI.NE.0) THEN
                NNOI    = M(IAN5(I)+3)
                IF (NCOPNP.EQ.1) THEN
                  NPOI  = -1
                ELSE
                  NPOI  = M(IAN5(I)+NNOI+4)
                ENDIF
                ININGI  = M(IAN5(I)+NNOI+NPOI+5)
                IF ((NDIM.EQ.2).AND.(ININGI.EQ.2)) THEN
C                    L'ELEMENT EST PEUT-ETRE COURBE
                     DO 2 II = 1,NBARET(NCGEI)
                     DO 2 JJ = 1,NLC
                        IF (M(IAN5(I)+NNOI+NPOI+5+II).EQ.RLC(JJ)) DCI=1
   2                 CONTINUE
                ENDIF
                IF ((NDIM.EQ.3).AND.(ININGI.EQ.1)) THEN
C                    L'ELEMENT EST PEUT-ETRE COURBE
                     DO 3 II = 1,NBFACE(NCGEI)
                     DO 3 JJ = 1,NLC
                        IF (M(IAN5(I)+NNOI+NPOI+5+II).EQ.RLC(JJ)) DCI=1
   3                 CONTINUE
                ENDIF
         ENDIF
C  NB DE NOEUDS DE I
                NNOI    = M(IAN5(I)+3)
C  MARQUAGE DES NOEUDS DE I
             DO 14 JJ = 1,NNOI
                 MARK(M(IAN5(I)+3+JJ)) = 1
  14         CONTINUE
         DO 15 J = I+1,NE
                NCGEJ   = M(IAN5(J))
                NMAEJ   = M(IAN5(J)+1)
                NDSDJ   = M(IAN5(J)+2)
                DCJ     = 0
C  ELEMENT DEJA COLORIE ?
          IF (COL(J).NE.0) GOTO 15
C  ELEMENT COURBE ?
         IF (NMAEJ.NE.0) THEN
                NNOJ    = M(IAN5(J)+3)
                IF (NCOPNP.EQ.1) THEN
                  NPOJ  = -1
                ELSE
                  NPOJ  = M(IAN5(I)+NNOJ+4)
                ENDIF
                ININGJ  = M(IAN5(J)+NNOJ+NPOJ+5)
                IF ((NDIM.EQ.2).AND.(ININGJ.EQ.2)) THEN
C                    L'ELEMENT EST PEUT-ETRE COURBE
                     DO 4 II = 1,NBARET(NCGEJ)
                     DO 4 JJ = 1,NLC
                        IF (M(IAN5(J)+NNOJ+NPOJ+5+II).EQ.RLC(JJ)) DCJ=1
   4                 CONTINUE
                ENDIF
                IF ((NDIM.EQ.3).AND.(ININGJ.EQ.1)) THEN
C                    L'ELEMENT EST PEUT-ETRE COURBE
                     DO 5 II = 1,NBFACE(NCGEJ)
                     DO 5 JJ = 1,NLC
                        IF (M(IAN5(J)+NNOJ+NPOJ+5+II).EQ.RLC(JJ)) DCJ=1
   5                 CONTINUE
                ENDIF
         ENDIF
C  TESTS
                NNOJ    = M(IAN5(J)+3)
                DO 6 JJ = 1,NNOJ
                     IF (MARK(M(IAN5(J)+3+JJ)).EQ.1) GOTO 15
   6            CONTINUE
         IF ((NCGEI.EQ.NCGEJ).AND.(NDSDI.EQ.NDSDJ)
     &                       .AND.(DCI.EQ.DCJ))   THEN
C  ELEMENT COLORIABLE
                LV      = LV+1
                COL(J)  = -NC
                J1      = J1+1
                COR(J)  = J1
                IF (J1.GT.NE) THEN
                    WRITE (IMPRIM,203) J,J1,NE
                    STOP
                ENDIF
C  MARQUAGE DES NOEUDS DE J
             DO 18 JJ = 1,NNOI
                 MARK(M(IAN5(J)+3+JJ)) = 1
  18         CONTINUE
                IF (LV.EQ.LVECT) GOTO 17
         ENDIF
 15      CONTINUE
 17   COU(NC+1)  = J1
 12   CONTINUE
                NCMAX  = NC
C                          -- VERIFIER
      IF (COU(NC+1).NE.NE) THEN
          WRITE (IMPRIM,202) NC,NE,COU(NC+1)
          STOP
      ENDIF
C
C VERIFICATION
C ------------
C
      DO 20 J=1,NE
            IF (COL(J).GT.0) THEN
              WRITE (IMPRIM,205) J
              STOP
            ENDIF
            IF (COL(J).LT.-NC) THEN
               WRITE (IMPRIM,206) J
               STOP
            ENDIF
20    CONTINUE
C
      WRITE (IMPRIM,207) NC
C
      RETURN
      END
C
