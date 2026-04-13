      SUBROUTINE BLOMSD(NOEUD1,NOEUD2,NOEUD3,ND1,ND2,ND3,V,NIVO,VTG,
     +IMPRE,NTDL,LBDPDL,NFMUAD,MUDL,MUA3,NBLOCA,NEMUA,NOPA,A,
     +NFBD,NDSM,NB3,NBLOCB,NEB,NOPB,B)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                            SP  BLOMSD
C                            ----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  BLOCAGE DES D.L . A MATRICE PROFIL SYMETRIQUE OU NON
C  -----  MUDL  POINTEUR SUR LES COEFFICIENTS DIAGONAUX
C         LA MATRICE A ET/OU LES SECONDS MEMBRES B SONT SUR FICHIER A
C         ACCES DIRECT
C         VERSION REELLE DOUBLE PRECISION
C
C PARAMETRES D'ENTREE:
C  -------------------
C  NOEUD1 : VALEUR INITIALE DE L'INDEX DE LA BOUCLE SUR LES NOEUDS
C  NOEUD2 : VALEUR FINALE   DE L'INDEX DE LA BOUCLE SUR LES NOEUDS
C  NOEUD3 : PAS             DE L'INDEX DE LA BOUCLE SUR LES NOEUDS
C  ND1    : VALEUR INITIALE DE L'INDEX DE LA BOUCLE SUR LES D.L
C  ND2    : VALEUR FINALE   DE L'INDEX DE LA BOUCLE SUR LES D.L
C  ND3    : PAS             DE L'INDEX DE LA BOUCLE SUR LES D.L
C  V      : DU NOEUD NOEUD1 AU NOEUD NOEUD2 PAR PAS DE NOEUD3
C           LES D.L ND1 AU D.L ND2 PAR PAS DE ND3 SONT BLOQUES A LA
C           VALEUR  V
C  NIVO   : SOIT A(IA) COEFFICIENT DIAGONAL DU D.LA BLOQUER
C           B(I) COEFFICIENT DU SECOND MEMBRE A BLOQUER
C          =0  A(IA)=VTG . B NON MODIFIE
C          =1  B(IB)=VTG*V  . A NON MODIFIEE B(IB)=COEFS DE B DU D.L
C          =2  A(IA)=A(IA)*VTG  .B(IB)=A(IA)*VTG*V
C          =3  B(J)=B(J)-A(I,J)*V  POUR I D.L A BLOQUER A V
C              A(I,I)=VTG  A(I,J)=0. B(I)=V*VTG
C          =4  A(I,I)=VTG  A(I,J)=0. B NON MODIFIE
C  VTG   : SON EMPLOI EST CARACTERISE AU DESSUS
C  IMPRE : PARAMETRE D'IMPRESSION
C  NTDL  : ORDRE DE LA MATRICE A ET NBRE DES COLONNES DE B
C  LBDPDL: LARGEUR DE LA BANDE DE A OU PLUS GRANDE DIFFERENCE ENTRE 2
C          D.L D'UN MEME ELEMENT
C  NFMUAD: VALEUR ABSOLUE DU NO DU  DU FICHIER SUPPORT DE LA S.D MUA
C  MUDL  : MUDL(1)=0  MUDL(I+1) = ADRESSE DU I-EME COEF DIAGONAL
C          MUDL  POINTEUR PAR D.L           (-1 NON SYMETRIQUE)
C  MUA3  : POINTEUR SUR LA DERNIERE LIGNE DE CHAQUE PAGE DE A
C  NBLOCA: NBRE DE PAGES DE A DE LA S.D MUA
C  NEMUA : NO DU DERNIER ENREGISTREMENT ECRIT SUR NFMUADAVANT A (MUA5)
C  NOPA  : EN ENTREE ET SORTIE NO DE LA PAGE DE A (MUA5)
C          ACTUELLEMENT EN M.C
C  A     : MATRICE DE MUDL(NTDL+1) VARIABLES
C  NFBD  : VALEUR ABSOLUE DU NO DU  DU FICHIER SUPPORT DE LA S.D B
C  NDSM  : VALEUR MAX DU 1-ER INDICE DE B
C  NB3   : POINTEUR SUR LA DERNIERE 'COLONNE' DE CHAQUE PAGE DE B
C  NBLOCB: NBRE DE PAGES DE B DE LA S.D B
C  NEB   : NO DU DERNIER ENREGISTREMENT ECRIT SUR NFBDAVANT B (B4)
C  NOPB  : EN ENTREE ET SORTIE NO DE LA PAGE DE B (B4)
C          ACTUELLEMENT EN M.C
C  B     : SECONDS MEMBRES B(NDSM,NTDL) PRESENTEE AVEC 1 SEUL INDICE
C
C  ATTENTION :
C  ----------
C  LA FONCTION LRNDL1ADU ETRE EXECUTEE AU MOINS UNE FOIS AVANT L'ENTREE
C  DANS CETTE SUBROUTINE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR: A.PERRONNET LAN189 ET IRIA PARIS FEVRIER 1978
C ......................................................................
      DOUBLE PRECISION  V,X,A,B
      DIMENSION MUDL(*),A(*),B(*),NB3(*),MUA3(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
   22 FORMAT(/' SP BLOMSD : DU NOEUD',I6,' A',I6,' PAR PAS DE',I3,
     +' LES DL',I3,' A',I3,' PAR PAS DE',I3,' SONT FIXES A : ',E14.6)
C
      NCODST=0
      IF(MUDL(2).EQ.1) NCODST=1
      NIV=NIVO
      IF(NIV.GE.3) GOTO 100
C
   50         DO 1 I=NOEUD1,NOEUD2,NOEUD3
              IDL=NDL(I)
                   DO 2 K=ND1,ND2,ND3
                   X=VTG
                   IB=IDL+K
                   IF(NIV.EQ.1) GOTO 3
                   CALL NUPAG(IB,NBLOCA,MUA3,A,NFMUAD,NEMUA,NOPA)
                   IF(NCODST) 25,26,25
   25              ID=MUDL(IB+1)-MUDL(MUA3(NOPA)+1)
                   GOTO 27
   26              ID=IB-MUA3(NOPA)
   27              IF(NIV.EQ.0) GOTO 4
                   X=A(ID)
                   IF(X.EQ.0.D0 .OR. NCODST.EQ.0) X=1.D0
                   X=VTG*X
    4              A(ID)=X
                   IF(NIV.EQ.0) GOTO 2
    3              X=X*V
                   CALL NUPAG(IB,NBLOCB,NB3,B,NFBD,NEB,NOPB)
                   IB=(IB-NB3(NOPB)-1)*NDSM
                        DO 5 L=1,NDSM
                        B(IB+L)=X
    5                   CONTINUE
    2              CONTINUE
    1         CONTINUE
      GOTO 1000
C
C     LE NIVO EST SUPERIEUR OU EGAL A 3 : 3 OU 4.
C
  100 IF(NCODST.NE.0) GOTO 200
C
C     LA MATRICE A EST DIAGONALE
C
      NIV=2
      IF(NIVO.EQ.4) NIV=0
      GOTO 50
C
C     LA MATRICE A N EST PAS DIAGONALE
C
  200         DO 6 I=NOEUD1,NOEUD2,NOEUD3
              IDL=NDL(I)
                   DO 7 K=ND1,ND2,ND3
                   II=IDL+K
                   II1=II-1
                   IBM=MIN(NTDL,II+LBDPDL)
                   IA0=MUDL(II)
                   ID=MUDL(II+1)
                   CALL NUPAG(II,NBLOCA,MUA3,A,NFMUAD,NEMUA,NOPA)
                   IMI=II-ID+IA0+1
                   LTA=MUDL(MUA3(NOPA)+1)
                   ID=ID-LTA
                   IF(IMI.EQ.II)GO TO 9
                   IA=IA0-LTA
C
C                  COEFFICIENTS DE LA COLONNE II AU DESSUS DE LA DIAGONA
C
                        DO 10 L=IMI,II1
                        IA=IA+1
                        X=A(IA)
                        IF(X.EQ.0.)GOTO 10
                        IF(NIV.EQ.4) GOTO 11
                        X=-X*V
                        CALL NUPAG(L,NBLOCB,NB3,B,NFBD,NEB,NOPB)
                        IB=(L-NB3(NOPB)-1)*NDSM
                             DO  12 LL=1,NDSM
                             IB=IB+1
                             B(IB)=B(IB) +X
   12                        CONTINUE
   11                   A(IA)=0.
   10                   CONTINUE
C
C                  COEFFICIENT DIAGONAL
C
    9              A(ID)=VTG
                   IF(NIV.EQ.4) GOTO 13
                   X=VTG*V
                   CALL NUPAG(II,NBLOCB,NB3,B,NFBD,NEB,NOPB)
                   IB0=(II-NB3(NOPB)-1)*NDSM
                        DO 14 LL=1,NDSM
                        B(IB0+LL)=X
   14                   CONTINUE
C
C                  TRAITEMENT DES COEFFICIENTS SOUS DIAGONAUX DE A
C
   13              IF(II.GE.NTDL) GOTO 7
                   II1=II+1
                        DO 16 J=II1,IBM
                        JA0=MUDL(J)
                        JA1=MUDL(J+1)
                        JMI=J-JA1+JA0+1
                        IF(JMI.GT.II) GOTO 16
   17                   IA= JA1 -J + II
                        CALL NUPAG(J,NBLOCA,MUA3,A,NFMUAD,NEMUA,NOPA)
                        IA=IA-MUDL(MUA3(NOPA)+1)
C
   18                   X=A(IA)
                        IF(X.EQ.0.D0) GOTO 16
                        IF(NIV.EQ.4) GOTO 19
                        CALL NUPAG(J,NBLOCB,NB3,B,NFBD,NEB,NOPB)
                        IB=(J-NB3(NOPB)-1)*NDSM
                        X=-X*V
                             DO  20 LL = 1,NDSM
                             IB= IB+1
                             B(IB)=B(IB)+X
   20                        CONTINUE
   19                   A(IA)=0.D0
   16                   CONTINUE
    7              CONTINUE
    6         CONTINUE
C
C     SAUVEGARDE DES PAGES EN M.C. ET IMPRESSIONS EVENTUELLES
C
 1000 IF(ABS(IMPRE).LE.4) GOTO 21
      WRITE (IMPRIM,22) NOEUD1,NOEUD2,NOEUD3,ND1,ND2,ND3, V
   21 RETURN
      END
