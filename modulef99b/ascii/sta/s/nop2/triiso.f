      LOGICAL FUNCTION TRIISO(NOA,XA,YA,NOB,XB,YB,NOP,XP,YP,
     +                        X0,Y0,DMX,NX,DMY,NY,NPMAX,COOR,
     +                        PMAXT,PCLES,PINFO,PFILSG,PFILSD,PRACIN,
     +                        PMAXL,POINTS,PSUIV)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : RETOURNE : .TRUE. SI LE TRIANGLE ABP EST ISOLE, IE SI AUCUN DES
C ---                POINTS F DU FRONT VOISINS N'EST DANS ABP;
C                  .FALSE. SINON.
C IN :
C --
C NOA,XA,YA : NUMERO ET COORDONNEES DU SOMMET A.
C NOB,XB,YB : NUMERO ET COORDONNEES DU SOMMET B.
C NOP,XP,YP : NUMERO ET COORDONNEES DU SOMMET P.
C X0,Y0  : COORDONNEES DU COIN INFERIEUR GAUCHE DU MAILLAGE VIRTUEL.
C DM     : PAS DU MAILLAGE VIRTUEL.
C NX,NY  : NOMBRE DE CASES EN ABSCISSE ET ORDONNEE DU MAILLAGE VIRTUEL.
C NPMAX  : NOMBRE DE POINTS MAXIMAL DU MAILLAGE FINAL.
C COOR   : TABLEAU DES COORDONNEES DES POINTS DU MAILLAGE.
C PMAXT  : TAILLE MAXIMALE DE L'ARBRE DES POINTS DU FRONT.
C PCLES  : TABLEAU DES CLES DE L'ARBRE DES POINTS DU FRONT.
C PINFO  : TABLEAU DES TETES DE CHAINAGES DES LISTES DES POINTS.
C PFILSG : TABLEAU DU CHAINAGE DES FILS GAUCHES / DES PLACES VIDES.
C PFILSD : TABLEAU DU CHAINAGE DES FILS DROITS.
C PRACIN : POINTEUR SUR LA RACINE DE L'ARBRE DES POINTS DU FRONT.
C PMAXL  : TAILLE MAXIMALE DU TABLEAU PSUIV.
C POINTS : TABLEAU DES NUMEROS DES POINTS DU FRONT.
C PSUIV  : TABLEAU DU CHAINAGE DES LISTES / DES PLACES VIDES.
C
C APPELLE RCHCLE.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : E. SEVENO - INRIA 1992
C ......................................................................
      INTEGER NOA,NOB,NOP,NX,NY
      INTEGER PMAXT,PRACIN
      INTEGER PCLES(PMAXT),PINFO(PMAXT),PFILSG(PMAXT),PFILSD(PMAXT)
      INTEGER PMAXL,POINTS(PMAXL),PSUIV(PMAXL)
      INTEGER NPMAX
      REAL XA,YA,XB,YB,XP,YP,X0,Y0,DMX,DMY,COOR(2,NPMAX)
      INTEGER I,I0,I1,J,J0,J1,C,P,PERE,PT,NOF
      REAL R,XF,YF,DISTPF
      LOGICAL INTTRI
C             
      R = MAX( (XP-XA)*(XP-XA) + (YP-YA)*(YP-YA),
     ,         (XP-XB)*(XP-XB) + (YP-YB)*(YP-YB) )
      R = SQRT(R)
      I0 = MAX( INT((XP-R-X0)/DMX), 0)
      I1 = MIN( INT((XP+R-X0)/DMX), NX-1)
      J0 = MAX( INT((YP-R-Y0)/DMY), 0)
      J1 = MIN( INT((YP+R-Y0)/DMY), NY-1)
      TRIISO = .TRUE.
      I = I0
10    CONTINUE
        IF (I .LE. I1) THEN
          J = J0
20        CONTINUE
            IF (J .LE. J1) THEN
              C = I + J*NX
C------------ RECHERCHE DE LA CLE C DANS L'ARBRE DES POINTS DU FRONT ---
              CALL RCHCLE(C,PMAXT,PCLES,PFILSG,PFILSD,PRACIN,P,PERE)
C------------ SI C EXISTE, PARCOURS DE LA LISTE DES POINTS ASSOCIEE ----
              IF (P .NE. 0) THEN
                PT = PINFO(P)
30              CONTINUE
                  IF (PT .NE. 0) THEN
                    NOF = POINTS(PT)
C------------------ SI F#A, F#B, F#P (ON NE TESTE PAS LES POINTS A,B,P)
                    IF ((NOF.NE.NOA).AND.(NOF.NE.NOB).AND.(NOF.NE.NOP))
     +                THEN
                      XF = COOR(1,NOF)
                      YF = COOR(2,NOF)
                      DISTPF = (XF-XP)*(XF-XP) + (YF-YP)*(YF-YP)
C-------------------- SI F EST DANS LE DISQUE DE CENTRE P DE RAYON R ---
                      IF (DISTPF .LE. (R*R)) THEN
                        INTTRI=
     +                    DBLE((XB-XA)*(YF-YA)-(XF-XA)*(YB-YA)).GE.0.
     *              .AND. DBLE((XP-XB)*(YF-YB)-(XF-XB)*(YP-YB)).GE.0.
     +              .AND. DBLE((XA-XP)*(YF-YP)-(XF-XP)*(YA-YP)).GE.0.
C---------------------- SI LE POINT F EST DANS LE TRIANGLE ABP, ON SORT 
                        IF (INTTRI) THEN
                          TRIISO = .FALSE.
                          RETURN
                        ENDIF
                      ENDIF
                    ENDIF
C------------------ ON PASSE AU POINT SUIVANT DANS LA MEME LISTE -------
                    PT = PSUIV(PT)
                    GOTO 30
                  ENDIF
              ENDIF
C------------ ON PASSE A LA CASE SUIVANTE (AUTRE CLE) SUR LA MEME LIGNE
              J = J + 1
              GOTO 20
            ENDIF
C-------- ON PASSE A LA LIGNE SUIVANTE ---------------------------------
          I = I + 1
          GOTO 10
        ENDIF
      END

