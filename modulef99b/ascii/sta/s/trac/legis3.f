      SUBROUTINE LEGIS3( POSIT,DIFFY,DIFFX,SAUTY,COL,VALEUR,DIR,NUM)   
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRACER LA LEGENDE POUR LES ISOVALEURS
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ENTREES:    
C  -------
C     POSIT(1:3) : POSITION COURANTE DU CURSEUR DANS LA FENETRE
C     DIFFX,DIFFY: LES DIMENSIONS DE LA FENETRE ( NUMERO 2 )
C     SAUTY      : SAUT ENTRE DEUX LIGNES
C     COL        : SPECTRE DE COULEURS UTILISE POUR LES ISOVALEURS
C     VALEUR     : VALEURS DES ISOVALEURS
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : ARDESHIR GOLGOLAB  INRIA AOUT-1987
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      REAL LARG,LPARAM
      PARAMETER (LPARAM = 15.)
      DIMENSION POSIT(3),VALEUR(*),X(4),Y(4),POS(3),DIR(3)
      INTEGER COL(*),COLOR,OPTION,COULRF,ISTEP
      CHARACTER*16 STR,TEXTE(2)*40 
      REAL CX(4),CY(4)
C
      COMMON/ COMCHA /IELEM,LINDIC,IEQUI,NEQUI,NDSMT,NDT,NTAB4,IFLEC,
     +                VALMIN,VALMAX,SHRINK,RAPORT,FLECHE,VMIN,VMAX
      INTEGER COUL
C
      CALL DRAW3(0)
      COUL=COULRF(-2)
      CALL LIGH3(-1,-1,COUL)
C ------ PLACE DISPONIBLE
      IF (ABS(VALMIN) .GT. RINFO('GRAND')/3) THEN
        TEXTE(1) = ' MNEMONIQUE NON REPRESENTABLE '
        TEXTE(2) = ' MNEMONIC NOT DRAW '
        POSIT(2) =  POSIT(2) - 0.5*SAUTY
        ILANG = IINFO('LANGUE')
        CALL TRNOCA(TEXTE(ILANG+1),25,POSIT,DIR,DIR)
        RETURN
      ENDIF
      PLACE =  POSIT(2) - SAUTY
C ------ DIVISION DE CETTE PLACE POUR LES ISO.
      HAUT  = PLACE/FLOAT(NEQUI)
      LARG  = DIFFX/3.
      HAUTM = PLACE / (LPARAM*4)
      IFREQ =  MAX( NINT(FLOAT(NEQUI)/LPARAM) , 1 )
C ------ TRACE DES COULEURS
      X(1) = POSIT(1)
      X(2) = X(1) + LARG
      X(3) = X(2)
      X(4) = X(1)
      CALL INBCOL(NBCOL)
      IF ( NBCOL.GT.8 .AND. NUM.GT.0 ) THEN   
C         COULEURS ET (REMPLISSAGE OU CONTRAINTES  2D)
        ICOMP = 0
C       === ON AFFICHE LA VALEUR DU MAX ===
        WRITE ( STR,'(1P,G11.4)') VALMAX
        P = X(2)+LARG/10.
        Q = X(2)+LARG/4.
        COUL=COULRF(-2)
        CALL LIGH3(-1,-1,COUL)
        H = POSIT(2)
        POS(1) = Q + 0.75 * LARG 
        POS(2) = H
        CALL TRNOCA(STR,11,POS,DIR,DIR)
        DO 1 I=NEQUI,1,-1
           Y(1) = POSIT(2)
           Y(2) = Y(1)
           Y(3) = Y(2)-HAUT
           Y(4) = Y(3)
           COLOR = COL(I)
           CALL POLY2F(X,Y,4,COLOR,COLOR,0)
           IF (  MOD(I,IFREQ).EQ.0 .OR. I.EQ.NEQUI .OR. I.EQ.1 ) THEN
             ICOMP = ICOMP + 1
             H = Y(3)
C              = ON AFFICHE LA VALEUR EN BAS DU CARRE = VAL DU BAS
             IF (MOD(NEQUI,IFREQ) .NE.0 .AND. ICOMP .EQ. 2) THEN
                  IF ((PLACE - H) .LT. HAUTM ) GOTO 1
             ENDIF
            IF (IFREQ .NE.1 .AND. ICOMP .EQ. LPARAM+1) THEN
                  IF (H .LT. HAUTM) GOTO 1
            ENDIF
             P = X(2)+LARG/10.
             Q = X(2)+LARG/4.
             CALL MOV2TO(P,H)
             CALL LIN2TO(Q,H)
             WRITE ( STR ,'(1P,G11.4)') VALEUR(I)
             POS(1) = Q+LARG/10.
             POS(2) = H 
             CALL LIGH3(-1,-1,COULRF(-2))
             CALL TRNOCA(STR,11,POS,DIR,DIR)
          ENDIF
          POSIT(2) = POSIT(2)-HAUT
    1   CONTINUE
      ELSE IF ( NUM .EQ. 2 ) THEN  
C       PAS DE COULEUR CONTRAINTES 2D ==> HACHURES
        ICOMP = 0
C       === ON AFFICHE LA VALEUR DU MAX ===
        WRITE ( STR,'(1P,G11.4)') VALMAX
        P = X(2)+LARG/10.
        Q = X(2)+LARG/4.
        COUL=COULRF(-2)
        CALL LIGH3(-1,-1,COUL)
        H = POSIT(2)
        POS(1) = Q + LARG 
        POS(2) = H
        CALL TRNOCA(STR,11,POS,DIR,DIR) 
        ISTEP =  MAX( NEQUI / LPARAM , LPARAM )
        HAUT  =  PLACE / (  NEQUI / ISTEP + 2 )
        DO 11 I=NEQUI,1,-ISTEP
           Y(1) = POSIT(2)
           Y(2) = Y(1)
           Y(3) = Y(2)-HAUT
           Y(4) = Y(3)
           COLOR = COL(I)
           CX(1) = X(1)
           CX(2) = X(2)
           CX(3) = X(3)
           CX(4) = X(4)
           CY(1) = Y(4)
           CY(2) = Y(3)
           CY(3) = Y(2)
           CY(4) = Y(1) 
           CALL HACHUN(4,CX,CY,3.141592653/4.,COLOR/1000.)
CCC          IF (  MOD(I,IFREQ).EQ.0 .OR. I.EQ.NEQUI .OR. I.EQ.1 ) THEN
             ICOMP = ICOMP + 1
             H = Y(3)
C              = ON AFFICHE LA VALEUR EN BAS DU CARRE = VAL DU BAS
C             IF (MOD(NEQUI,IFREQ) .NE.0 .AND. ICOMP .EQ. 2) THEN
C                  IF ((PLACE - H) .LT. HAUTM ) GOTO 11
C             ENDIF
C            IF (IFREQ .NE.1 .AND. ICOMP .EQ. LPARAM+1) THEN
C                  IF (H .LT. HAUTM) GOTO 11
C            ENDIF
             P = X(2)+LARG/10.
             Q = X(2)+LARG/4.
             CALL MOV2TO(P,H)
             CALL LIN2TO(Q,H)
             WRITE ( STR ,'(1P,G11.4)') VALEUR(I)
             POS(1) = Q+LARG/10.
             POS(2) = H 
             CALL LIGH3(-1,-1,COULRF(-2))
             CALL TRNOCA(STR,11,POS,DIR,DIR)
CCCCC          ENDIF
          POSIT(2) = POSIT(2)-HAUT
   11   CONTINUE
      ELSE
C       PAS DE COULEUR OU TRAITS
C       NBCOL <= 8   |  NUM <= 0     ---->  ISO AU TRAITS
        ICOMP = 0
        DO 2 I=NEQUI,1,-1
          POSIT(2) = POSIT(2) - HAUT
          IF (   MOD(I,IFREQ).EQ.0 .OR. I.EQ.NEQUI .OR. I.EQ.1 ) THEN
             ICOMP = ICOMP + 1
             H = POSIT(2) + HAUT / 2.
             IF (MOD(NEQUI,IFREQ) .NE.0 .AND. ICOMP .EQ. 2) THEN
                  IF ((PLACE - H) .LT. HAUTM ) GOTO 2
             ENDIF
            IF (IFREQ .NE.1 .AND. ICOMP .EQ. LPARAM+1) THEN
                  IF (H .LT. HAUTM) GOTO 2
            ENDIF
             WRITE ( STR ,'(I3)') I
             POS(1)= POSIT(1)
             POS(2) = H
             CALL DRAW3(0)
             IF(NUM.EQ.0.OR.NBCOL.GT.8)THEN
               CALL LIGH3(-1,-1,COL(I))
             ELSE
               CALL LIGH3(-1,-1,COULRF(-2))
             ENDIF
             CALL TRNOCA(STR,3,POS,DIR,DIR)
             P = X(1)+LARG/3.
             Q = P +LARG/4.
             IF(NBCOL.LE.8)THEN
               CALL DRAW3(MOD(I,4))
             ELSEIF(NUM.EQ.0.OR.NBCOL.GT.8)THEN
               CALL DRAW3(0)
             ELSE
               CALL DRAW3(MOD(I,4))
             ENDIF
             CALL MOV2TO(P,H)
             CALL LIN2TO(Q,H)
             CALL DRAW3(0)
             STR(1:)='            '
             WRITE ( STR ,'(1P,G11.4)') VALEUR(I)
             POS(1) = Q+LARG/10.
             POS(2) = H
             CALL TRNOCA(STR,11,POS,DIR,DIR)
          ENDIF
    2   CONTINUE
      ENDIF
      END
