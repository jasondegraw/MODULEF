      SUBROUTINE REMNE1(M,MILFOR,NPEL,ETRE,NPROV,NN1,NOPT,TAR,TARR,
     +   L1TAR,L2TAR,EXIS,X,NDIM,NPO,I1,IAN,NBGR,NAR,NBAR,NTYPE,LSUP,
     +   FORCE,MILIEU)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT :  VERIFIER Q UN ELEMENT A DES CARACTERISTIQUES SPECIALES ET
C   ----   FIGURE  DANS LES TABLEAUX MIL7 A MILA  (FOR7 A FORA)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   MILFOR  : ADRESSE DU TABLEAU CONCERNE
C   NPEL  : NUMERO DU PREMIER  ELEMENT  DU GROUPE
C   ETRE  : TABLEAU QUI POINTE SUR LES TABLEAUX  MIL6-9 (FOR6-9)
C   NPROV : 1  SI  S.D. MILI   -   2  SI  S.D. FORC
C   NOPT  : EN RETOUR  - TYPE DU MATERIAU   >0  ISOTROPE
C                                           <0  ANISOTROPE
C   NN1   : INDICE DANS MILI(FORC) DE L'ELEMENT  QUI SE REFERE A MILFOR
C   TAR,TARR
C         : TABLEAU A REMNEWR
C   L1TAR, L2TAR  
C         : DIMENSION DES TABLEAUX TAR ET TARR
C   EXIS  : TABLEAU MIL2(FOR2) - FONCTION DE NPROV
C   X     : COORDONNEES DES SOMMETS DE L ELEMENT COURANT
C   NTYPE : TYPE DE L'ELEMENT (2 SIMPLE, 5 DOUBLE)
C   LSUP  : NOMBRE D'ELEMENTS DU GROUPE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : MARINA ROTTMAN  ** INRIA **   1977
C                                   MODIFIE 1990
C  ...................................................................
      INTEGER ETRE,EXIS
      INTEGER TAR, TARR, L1TAR, L2TAR
      DIMENSION M(*),NAR(*),X(LSUP,NPO,*),TAR(*),TARR(*),ETRE(4,2),
     +          EXIS(*),NOPT(LSUP,*),MILFOR(7,*),XYZP(60) 
      EXTERNAL FORCE,MILIEU
C
C  AVANT D'APPELER REMNEW, ON RECOPIE DANS LE TABLEAU 
C  XYZP LES COORDONNEES DE L'ELEMENT COURANT
C      
      IMPRIM = IINFO ('I')
      IF (NPROV .EQ. 1 .OR.  NPROV .EQ. 3 .OR.  NPROV .EQ. 5) THEN
C         ON TRAVAILLE AVEC LA SD MILI
         N1 = 1
      ELSE IF (NPROV .EQ. 2 .OR.  NPROV .EQ. 4 .OR.  NPROV .EQ. 6) THEN
C         ON TRAVAILLE AVEC LA SD FORC
         N1 = 2
      ELSE
         WRITE(IMPRIM,100) NPROV 
         CALL TILT
      ENDIF
C
C ---    VERIFIER QUE LE TABLEAU EXISTE   ---
      IF( EXIS(NN1) .EQ. 0 ) RETURN
      KK1 = 1
      KK2 = 1
      DO 1 LV = 1,LSUP
C         NEL = NPEL+LV
         NEL = NPEL+LV-1
         IF ( NEL .EQ. MILFOR(1,ETRE(NN1-4,N1)) ) THEN
            N = ETRE(NN1-4,N1)
            ETRE(NN1-4,N1) = ETRE(NN1-4,N1) + 1
            NBG = -EXIS(NN1)
C
C           REMISE A ZERO DES VALEURS DES MATERIAUX
C           ---------------------------------------
            NB = MAX0(1,NBAR)
            LT = NB*L1TAR
            DO 5 IN=1,LT
               TAR(KK1+IN-1) = 0.
 5          CONTINUE
            LT = NB*L2TAR
            DO 6 IN=1,LT
               TARR(KK2+IN-1) = 0.
 6          CONTINUE
C           ---     NUMERO D OPTION   ---
   11       CONTINUE
            NUM = MILFOR(3,N)
            NUM1 = MAX0(1,NUM) 
            CALL SCOPY(NPO*NDIM,X(LV,1,1),LSUP,XYZP,1)
            CALL REMNEW(M,MILFOR,TAR(KK1),TARR(KK2),L1TAR,L2TAR,NEL,
     +            NPROV,NOPT(LV,NUM1),XYZP,NDIM,NPO,I1,NUM,IAN,NBG,
     +            NTYPE,1,FORCE,MILIEU)
            IF (NEL .EQ. MILFOR(1,N+1) ) THEN
               N = N+1
               ETRE(NN1-4,N1) = ETRE(NN1-4,N1) + 1
            GOTO 11
            END IF
C
C           EVENTUELLE MISE A JOUR DES NUMEROS DE REFERENCE
C
            DO 4 I=1,NBAR
               IF( NAR(I) .EQ. 0 ) NAR(I) = 1000
    4       CONTINUE
        END IF
        KK1 = KK1+L1TAR
        KK2 = KK2+L2TAR
 1    CONTINUE
C
 100  FORMAT( '%% ERREUR REMNE1 : NPROV = ',I4,                         #F
     &          ' LES VALEURS POSSIBLES SONT 1, 2, 3, 4, 5 OU 6')       #F
C100  FORMAT( '%% ERROR REMNE1 : NPROV = ',I4,                          #GB
C    &          ' THE ACCEPTABLE VALUES ARE 1, 2, 3, 4, 5 OR 6')        #GB
      END
