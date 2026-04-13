      LOGICAL FUNCTION SEGISO(NO1,X1,Y1,NO2,X2,Y2,RAYSEG,X0,Y0,
     +                        DMX,NX,DMY,NY,
     +                        SMAXT,SCLES,SINFO,SFILSG,SFILSD,SRACIN,
     +                        SMAXL,SEG1,SEG2,SSUIV,NPMAX,COOR)

C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : RETOURNE : .TRUE. SI LE SEGMENT (NO1,NO2) EST ISOLE DES SEGMENTS
C ---                VOISINS, IE S'IL NE COUPE AUCUN SEGMENT DU FRONT;
C                  .FALSE. SINON.
C
C IN :
C --
C NO1,X1,Y1  : NUMERO ET COORDONNEES DE L'ORIGINE DU SEGMENT A TESTER.
C NO2,X2,Y2  : NUMERO ET COORDONNEES DE L'EXTREMITE DU SEGMENT A TESTER.
C RAYSEG : RAYON DE RECHERCHE DES SEGMENTS VOISINS.
C X0,Y0  : COORDONNEES DU COIN INFERIEUR GAUCHE DU MAILLAGE VIRTUEL.
C DM     : PAS DU MAILLAGE VIRTUEL.
C NX,NY  : NOMBRE DE CASES EN ABSCISSE ET ORDONNEE DU MAILLAGE VIRTUEL.
C SMAXT  : TAILLE MAXIMALE DE L'ARBRE DES SEGMENTS DU FRONT.
C SCLES  : TABLEAU DES CLES DE L'ARBRE DES SEGMENTS DU FRONT.
C SINFO  : TABLEAU DES TETES DE CHAINAGES DES LISTES DES SEGMENTS.
C SFILSG : TABLEAU DU CHAINAGE DES FILS GAUCHES / DES PLACES VIDES.
C SFILSD : TABLEAU DU CHAINAGE DES FILS DROITS.
C SRACIN : POINTEUR SUR LA RACINE DE L'ARBRE DES SEGMENTS DU FRONT.
C SMAXL  : TAILLE MAXIMALE DU TABLEAU SSUIV.
C SEG1   : TABLEAU DES NUMEROS DES ORIGINES DES SEGMENTS DU FRONT.
C SEG2   : TABLEAU DES NUMEROS DES EXTREMITES DES SEGMENTS DU FRONT.
C SSUIV  : TABLEAU DU CHAINAGE DES LISTES / DES PLACES VIDES.
C NPMAX  : NOMBRE DE POINTS MAXIMAL DU MAILLAGE FINAL.
C COOR   : TABLEAU DES COORDONNEES DES SOMMETS DU MAILLAGE.
C
C APPELLE RCHCLE.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : E. SEVENO - INRIA 1992
C ......................................................................
  
      INTEGER NO1,NO2,NX,NY
      INTEGER SMAXT,SRACIN
      INTEGER SCLES(SMAXT),SINFO(SMAXT),SFILSG(SMAXT),SFILSD(SMAXT)
      INTEGER SMAXL,SEG1(SMAXL),SEG2(SMAXL),SSUIV(SMAXL)
      INTEGER NPMAX
      REAL X1,Y1,X2,Y2,RAYSEG,X0,Y0,DMX,DMY,COOR(2,NPMAX)

      INTEGER I,I0,I1,J,J0,J1,K,DETNUL,C,P,PERE,PT,NO3,NO4
      REAL XMIL,YMIL,X3,Y3,X4,Y4,DET(4)
      LOGICAL TEST
      LOGICAL INTSEG
                            
      XMIL = (X1 + X2) / 2.
      YMIL = (Y1 + Y2) / 2.
      I0 = MAX( INT((XMIL-RAYSEG-X0)/DMX), 0)
      I1 = MIN( INT((XMIL+RAYSEG-X0)/DMX), NX-1)
      J0 = MAX( INT((YMIL-RAYSEG-Y0)/DMY), 0)
      J1 = MIN( INT((YMIL+RAYSEG-Y0)/DMY), NY-1)

      SEGISO = .TRUE.
      I = I0
10    CONTINUE
        IF (I .LE. I1) THEN
          J = J0
20        CONTINUE
            IF (J .LE. J1) THEN
              C = I + J*NX
C------------ RECHERCHE DE LA CLE C DANS L'ARBRE DES SEGMENTS DU FRONT -
              CALL RCHCLE(C,SMAXT,SCLES,SFILSG,SFILSD,SRACIN,P,PERE)
C------------ SI C EXISTE, PARCOURS DE LA LISTE DES SEGMENTS ASSOCIEE --
              IF (P .NE. 0) THEN
                PT = SINFO(P)                    
30              CONTINUE
                  IF (PT .NE. 0) THEN
C------------------ NUMEROS DES EXTREMITES DU SEGMENT ------------------
                    NO3 = SEG1(PT)
                    NO4 = SEG2(PT)
C------------------ SI LE SEGMENT EST A TESTER, ON PREND SES COORDONNEES
                    TEST = .NOT.((NO1.EQ.NO3) .OR. (NO1.EQ.NO4) .OR.
     +                           (NO2.EQ.NO3) .OR. (NO2.EQ.NO4))
                    IF (TEST) THEN
                      X3 = COOR(1,NO3)
                      Y3 = COOR(2,NO3)
                      X4 = COOR(1,NO4)
                      Y4 = COOR(2,NO4)
                      DET(1) = (X2-X1)*(Y3-Y1) - (X3-X1)*(Y2-Y1)
                      DET(2) = (X2-X1)*(Y4-Y1) - (X4-X1)*(Y2-Y1)
                      DET(3) = (X4-X3)*(Y1-Y3) - (X1-X3)*(Y4-Y3)
                      DET(4) = (X4-X3)*(Y2-Y3) - (X2-X3)*(Y4-Y3)
                      DETNUL = 0
                      DO 40 K = 1,4
                        IF (DET(K) .EQ. 0.) THEN
                          DETNUL = DETNUL + 1
                        ENDIF
40                    CONTINUE
C-------------------- SI LES 4 DETERMINANTS SONT NON NULS --------------
                      IF (DETNUL .EQ. 0) THEN
                        INTSEG = (DET(1)*DET(2) .LT. 0.) .AND.
     +                           (DET(3)*DET(4) .LT. 0.)
C-------------------- SINON SI 1 SEUL DETERMINANT EST NUL --------------
                      ELSE IF (DETNUL .EQ. 1) THEN
                        INTSEG = (DET(1)*DET(2) .LT. 0.) .OR.
     +                           (DET(3)*DET(4) .LT. 0.)
C-------------------- SINON SI 2 DETERMINANTS SONT NULS ----------------
                      ELSE IF (DETNUL .EQ. 2) THEN
                        INTSEG = .FALSE.
C-------------------- SINON (LES 4 DETERMINANTS SONT NULS) -------------
                      ELSE
C---------------------- SI LA PENTE DES SEGMENTS EST INFERIEURE A 1 ----
                        IF (ABS(Y2-Y1) .LE. ABS(X2-X1)) THEN
                          INTSEG = ((X1.GT.X3) .AND. (X1.LT.X4)) .OR.
     +                             ((X1.GT.X4) .AND. (X1.LT.X3)) .OR.
     +                             ((X2.GT.X3) .AND. (X2.LT.X4)) .OR.
     +                             ((X2.GT.X4) .AND. (X2.LT.X3)) .OR.
     +                             ((X3.GT.X1) .AND. (X3.LT.X2)) .OR.
     +                             ((X3.GT.X2) .AND. (X3.LT.X1)) .OR.
     +                             ((X4.GT.X1) .AND. (X4.LT.X2)) .OR.
     +                             ((X4.GT.X2) .AND. (X4.LT.X1))
C---------------------- SINON (PENTE STRICTEMENT SUPERIEURE A 1) -------
                        ELSE
                          INTSEG = ((Y1.GT.Y3) .AND. (Y1.LT.Y4)) .OR.
     +                             ((Y1.GT.Y4) .AND. (Y1.LT.Y3)) .OR.
     +                             ((Y2.GT.Y3) .AND. (Y2.LT.Y4)) .OR.
     +                             ((Y2.GT.Y4) .AND. (Y2.LT.Y3)) .OR.
     +                             ((Y3.GT.Y1) .AND. (Y3.LT.Y2)) .OR.
     +                             ((Y3.GT.Y2) .AND. (Y3.LT.Y1)) .OR.
     +                             ((Y4.GT.Y1) .AND. (Y4.LT.Y2)) .OR.
     +                             ((Y4.GT.Y2) .AND. (Y4.LT.Y1))
                        ENDIF
                      ENDIF
C-------------------- SI LES DEUX SEGMENTS SE COUPENT, ON SORT ---------
                      IF (INTSEG) THEN
                        SEGISO = .FALSE.
                        RETURN
                      ENDIF
                    ENDIF
C------------------ ON PASSE AU SEGMENT SUIVANT DANS LA MEME LISTE -----
                    PT = SSUIV(PT)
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

