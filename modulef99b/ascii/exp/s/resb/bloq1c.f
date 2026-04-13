      SUBROUTINE BLOQ1C(NOEUD1,NOEUD2,NOEUD3,ND1,ND2,ND3,V,NIVO,VTG,
     +IMPRE,NTDL,LBDPDL,NCODST,MUDL,A,NDSM,B,   A1,B1)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                            SP  BLOQ1C
C                            ----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  BLOCAGE DES D.L . A MATRICE PROFIL SYMETRIQUE OU NON
C  -----  MUDL  POINTEUR SUR LES COEFFICIENTS DIAGONAUX
C         VERSION COMPLEXE SIMPLE PRECISION
C
C PARAMETRES D'ENTREE:
C  -------------------
C  NOEUD1 : VALEUR INITIALE DE L'INDEX DE LA BOUCLE SUR LES NOEUDS
C  NOEUD2 : VALEUR FINALE DE L'INDEX DE LA BOUCLE SUR LES NOEUDS
C  NOEUD3 : PAS DE L'INDEX DE LA BOUCLE SUR LES NOEUDS
C  ND1    : VALEUR INITIALE  DE L'INDEX DE LA BOUCLE SUR LES D.L
C  ND2    : VALEUR FINALE   DE L'INDEX DE LA BOUCLE SUR LE D.L
C  ND3    : PAS DE L'INDEX DE LA BOUCLE SUR LES D.L
C  V      : DU NOEUD NOEUD1 AU NOEUD NOEUD2 PAR PAS DE NOEUD3
C           LES D.L ND1 AU D.L ND2 PAR PAS DE ND3 SONT BLOQUES A LA
C           VALEUR  V (COMPLEXE SIMPLE PRECISION )
C  NIVO   : SOIT A(IA) COEFFICIENT DIAGONAL DU D.LA BLOQUER
C           B1(I) COEFFICIENT DU SECOND MEMBRE A BLOQUER
C          =0  A1(IA)=VTG . B1 NON MODIFIE
C          =1  B1(IB)=VTG*V  . A1 NON MODIFIEE B1(IB)=COEFS DE B1 DU D.L
C          =2  A1(IA)=A(IA)*VTG  .B1(IB)=A(IA)*VTG*V
C          =3  B1(J)=B(J)-A(I,J)*V  POUR I D.L A BLOQUER A V
C              A1(I,I)=VTG  A1(I,J)=0. B1(I)=V*VTG
C          =4  A1(I,I)=VTG  A1(I,J)=0. B1 NON MODIFIE
C  VTG   : SON EMPLOI EST CARACTERISE AU DESSUS
C  IMPRE : PARAMETRE D'IMPRESSION
C  NTDL  : ORDRE DE LA MATRICE A ET NBRE DES COLONNES DE B
C  LBDPDL: LARGEUR DE LA BANDE DE A OU PLUS GRANDE DIFFERENCE ENTRE 2
C          D.L D'UN MEME ELEMENT
C  NCODST: CODE DE STOCKAGE DE LA MATRICE A (1 SYMETRIQUE)
C          MUDL  POINTEUR PAR D.L           (-1 NON SYMETRIQUE)
C                                           (0 DIAGONALE)
C  MUDL  : MUDL(1)=0  MUDL(I+1) = ADRESSE DU I-EME COEF DIAGONAL
C  A     : MATRICE DE MUDL(NTDL+1) VARIABLES
C          ( COMPLEXE SIMPLE PRECISION )
C  B     : SECONDS MEMBRES B(NDSM,NTDL) PRESENTEE AVEC 1 SEUL INDICE
C          ( COMPLEXE SIMPLE PRECISION )
C
C PARAMETRES DE SORTIE :
C  ---------------------
C  A1     : DOIT ETRE UNE COPIE DE A. SEULS CERTAINS COEF SONT MODIFIES
C  B1     : DOIT ETRE UNE COPIE DE B. SEULS CERTAINS COEF SONT MODIFIES
C           A1 ET B1 NE SONT PAS RECOPIES EN FIN D EXECUTION
C  ATTENTION :
C  ----------
C  LA FONCTION LRNDL1ADU ETRE EXECUTEE AU MOINS UNE FOIS AVANT L'ENTREE
C  DANS CETTE SUBROUTINE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : TECHSONIC      93 74 94 71 
C  D'APRES     : BLOQ1D 
C ......................................................................
      COMPLEX  V,A,B,A1,B1,X
      DIMENSION MUDL(*),A(*),B(*),A1(*),B1(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
C  22 FORMAT(' ** BLOQ1C : NODES ',I6,' A ',I6,' WITH STEP OF  ',I3,    #GB
C    +' , D.O.F ',I2,' A ',I2,' WITH STEP OF  ',I2,/,12X,' PUT AT ',    #GB
C    +'THE VALUE  (',2G15.7,')','                                       #GB
C    + ( NIVO = ',I2,' VTG = ', G15.7,' )')                             #GB
   22 FORMAT(' ** BLOQ1C : NOEUDS ',I6,' A ',I6,' PAR PAS DE ',I3,      #F
     +' , D.L ',I2,' A ',I2,' PAR PAS DE ',I2,/,12X,' MIS A ',          #F
     +'LA VALEUR (',2G15.7,')','                                        #F
     + ( NIVO = ',I2,' VTG = ', G15.7,' )')                             #F
C
      NIV=NIVO
      IF(NIV.GE.3) GOTO 100
C
   50         DO 1 I=NOEUD1,NOEUD2,NOEUD3
                IDL=NDL(I)
                DO 2 K=ND1,ND2,ND3
                   X=CMPLX(VTG)
                   IF(NIV.EQ.1) GOTO 3
                   ID=IDL+K
                   IF(NCODST.NE.0)THEN
                      ID=MUDL(ID+1)
                   ENDIF
                   IF(NIV.EQ.0) GOTO 4
                   X=A(ID)
                   IF(X.EQ.CMPLX(0.).OR. NCODST.EQ.0)THEN
                     X=CMPLX(1.)
                   ENDIF
                   X=CMPLX(VTG)*X
    4              CONTINUE
                   A1(ID)=X
                   IF(NIV.EQ.0) GOTO 2
    3              CONTINUE
                   X=X*V
                   IB=(IDL+K-1)*NDSM
                   DO 5 L=1,NDSM
                     B1(IB+L)=X
    5              CONTINUE
    2           CONTINUE
    1         CONTINUE
      GOTO 1000
C
C     LE NIV EST SUPERIEUR OU EGAL A 3 : 3 OU 4.
C
  100 CONTINUE
      IF(NCODST.NE.0) GOTO 200
C
C     LA MATRICE EST DIAGONALE
C
      NIV=2
      IF(NIVO.EQ.4)THEN
         NIV=0
      ENDIF
      GOTO 50
C
C     LA MATRICE N EST PAS DIAGONALE
C
  200         DO 6 I=NOEUD1,NOEUD2,NOEUD3
                 IDL=NDL(I)
                 DO 7 K=ND1,ND2,ND3
                   II=IDL+K
                   II1=II-1
                   IB0=II1*NDSM
                   IBM=MIN0(NTDL,II+LBDPDL)
                   IA0=MUDL(II)
                   ID=MUDL(II+1)
                   IH=ID-IA0-1
                   IF(NCODST.NE.-1)GO TO 8
C                  A NON SYMETRIQUE
                   JA1=IA0
                   IH=IH/2
                   IA0=IA0+IH
    8              CONTINUE
                   IA=IA0
                   IMI=II-IH
                   IF(IH.EQ.0) GO TO 9
C
C                  COEFFICIENTS DE LA COLONNE II AU DESSOUS DE LA DIAGON
C
                    DO 10 L=IMI,II1
                        IA=IA+1
                        JA1=JA1+1
                        X=A(IA)
                        IF(X.EQ.CMPLX(0.))GOTO 11
                        IF(NIV.EQ.4) GOTO 11
                        X=-X*V
                        IB=(L-1)*NDSM
                             DO  12 LL=1,NDSM
                             IB=IB+1
                             B1(IB)=B(IB) +X
   12                        CONTINUE
   11                   CONTINUE
                        A1(IA)=CMPLX(0.)
                        IF(NCODST.EQ.1) GOTO 10
                        A1(JA1)=CMPLX(0.)
   10                CONTINUE
C
C                  COEFFICIENT DIAGONAL
C
    9              CONTINUE
                   A1(ID)=CMPLX(VTG)
                   IF(NIV.EQ.4) GOTO 13
                   X=CMPLX(VTG)*V
                   DO 14 LL=1,NDSM
                        B1(IB0+LL)=X
   14              CONTINUE
C
C                  TRAITEMENT DES COEFFICIENTS SOUS DIAGONAUX DE A
C
   13              CONTINUE
                   IF(II.GE.NTDL) GOTO 7
                   II1=II+1
                        DO 16 J=II1,IBM
                        JA0=MUDL(J)
                        JA1=MUDL(J+1)
                        JH=JA1-JA0-1
                        IF(NCODST.EQ.-1)THEN
                          JH=JH/2
                        ENDIF
                        JMI=J-JH
                        IF(JMI.GT.II) GOTO 16
                        IF(NCODST.EQ.1) GOTO 17
C                       A NON SYMETRIQUE CALCUL DE LADRESSE DE A(J,II)
                        IA=JA0-J+II+JH+1
                        GOTO 18
C                       A SYMETRIQUE
   17                   CONTINUE
                        IA= JA1 -J + II
C
   18                   CONTINUE
                        X=A(IA)
                        IF(X.EQ.CMPLX(0.)) GOTO 16
                        IF(NIV.EQ.4) GOTO 19
                        IB=(J-1)*NDSM
                        X=-X*V
                             DO  20 LL = 1,NDSM
                             IB= IB+1
                             B1(IB)=B(IB)+X
   20                        CONTINUE
   19                   CONTINUE
                        A1(IA)=CMPLX(0.)
                        IF(NCODST.EQ.-1) A1(JA1-J+II)=CMPLX(0.)
   16                   CONTINUE
    7              CONTINUE
    6         CONTINUE
C
C     IMPRESSIONS EVENTUELLES
C
 1000 IF(IABS(IMPRE).LE.6) RETURN   
      WRITE (IMPRIM,22) NOEUD1,NOEUD2,NOEUD3,ND1,ND2,ND3, V,NIVO,VTG
      END
