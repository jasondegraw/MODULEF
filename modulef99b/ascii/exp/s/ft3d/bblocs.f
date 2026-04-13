      SUBROUTINE BBLOCS(X,Y,Z,N,BX,BY,BZ,NBBARY,CHAINE)
      INTEGER N,NBBARY
      INTEGER CHAINE(N)
      REAL X(N),Y(N),Z(N),BX(NBBARY),BY(NBBARY),BZ(NBBARY)
C    
C     EN ENTREE N POINTS X,Y,Z
C               ET NBBARY = NOMBRE DE BARY_CENTRES DESIRES
C     EN SORTIE LES NBBARY BARY_CENTRES TROUVES  BX,BY,BZ
C               CHAINE(I) POINTE SUR LE BARY_CENTRE AUQUEL 
C                  LE POINT X(I),Y(I),Z(I) APPARTIENT
C
C    
      INTEGER MXPOWER
      PARAMETER(MXPOWER=8)
      INTEGER MXBARY
      PARAMETER(MXBARY=2**MXPOWER)
      INTEGER R,V,B
      INTEGER NBBLOC,WEIGHT
      INTEGER I,J,K,M,RI,BI,VI,IC
      INTEGER RMIN(MXBARY),RMAX(MXBARY)
      INTEGER VMIN(MXBARY),VMAX(MXBARY)
      INTEGER BMIN(MXBARY),BMAX(MXBARY)
      INTEGER TETE(MXBARY),CLASVO(MXBARY),HISTO(MXBARY)
      INTEGER DIAGON(MXBARY)
      REAL XMI,XMA,YMI,YMA,ZMI,ZMA
      INTEGER RANG,DMAX,W,VAR,ITMAX,NBBOUC,ICOMPT,KMIN,NEXT
      LOGICAL MANQUE
C
C
      CALL WCHARS('                         BLOCS')
C
      IF(NBBARY.GT.MXBARY)THEN
        CALL WCHARI(NBBARY,
     +   ' LE NOMBRE DE BARYCENTRES DEMANDE EST TROP GRAND')            #FR
c    +   ' YOU ASK FOR TOO MUCH BARYCENTERS')                           #GB
        RETURN
      ELSEIF(N.LE.NBBARY)THEN
        CALL WCHARI(NBBARY,
     +             'BARY_CENTRES SONT DEMANDES, ET ON A SEULEMENT')     #FR
C    +             'BARY_CENTERS ARE MANDATORY, AND WE HAVE ONLY')      #GB
        CALL WCHARI(N,' COULEURS DIFFERENTES ?')                        #FR
c       CALL WCHARI(N,' DIFFERENT COLORS ?')                            #GB
        DO 204 I=1,N
          BX(I)=X(I)
          BY(I)=Y(I)
          BZ(I)=Z(I)
          CHAINE(I)=I
204     CONTINUE
        DO 205 I=N+1,NBBARY
          BX(I)=0.
          BY(I)=0.
          BZ(I)=0.
          CHAINE(I)=I
205     CONTINUE
        RETURN
      ENDIF
C
C      INITIALISATIONS
      XMI=X(1)
      XMA=X(1)
      YMI=Y(1)
      YMA=Y(1)
      ZMI=Z(1)
      ZMA=Z(1)
C     
      DO 206 I=1,N
        XMI=MIN(XMI,X(I))
        XMA=MAX(XMA,X(I))
        YMI=MIN(YMI,Y(I))
        YMA=MAX(YMA,Y(I))
        ZMI=MIN(ZMI,Z(I))
        ZMA=MAX(ZMA,Z(I))
        CHAINE(I)=I+1
206   CONTINUE
      IF(XMI.EQ.XMA)XMA=XMA+1.
      IF(YMI.EQ.YMA)YMA=YMA+1.
      IF(ZMI.EQ.ZMA)ZMA=ZMA+1.
      CHAINE(N)=0
      DO 207 I=1,NBBARY
        RMIN(I)=MXBARY
        VMIN(I)=MXBARY
        BMIN(I)=MXBARY
        RMAX(I)=0
        VMAX(I)=0
        BMAX(I)=0
        TETE(I)=0
        BX(I)=0
        BY(I)=0
        BZ(I)=0
207   CONTINUE
      TETE(1)=1
C
C     RECHERCHE ET CONCENTRATION DU PREMIER BLOC
C     INITIALISATION DU CHAINAGE
C
      RMIN(1)=0
      VMIN(1)=0
      BMIN(1)=0
      RMAX(1)=MXBARY
      VMAX(1)=MXBARY
      BMAX(1)=MXBARY
C
C     RECHERCHE DU NOMBRE D'ITERATIONS A EFFECTUER
C
      ITMAX=1
      DO 201 I=1,MXPOWER+1
        ITMAX=2*ITMAX
         IF(ITMAX.GT.NBBARY)THEN
           ITMAX=I-1
           GOTO 31
         ENDIF
201   CONTINUE
C     DIVISION DES BLOCS EN BLOCS PLUS PETITS
C     INITIALISATION
31    CONTINUE
      MANQUE=.TRUE.
      NBBLOC=1
      RANG=1

C     BOUCLE DE DIVISION
      DO 202 NBBOUC=1,ITMAX+1
C       AJUSTEMENT DU NOMBRE DE BOUCLES / A UNE PUISSANCE DE 2
32      CONTINUE
        IF(NBBOUC.GT.ITMAX)THEN
          RANG=NBBARY-NBBLOC
          IF(RANG.LE.0)GOTO 100
C         CLASSEMENT DES RANG BARY MANQUANTS
          DO 208 J=1,NBBLOC
            DIAGON(J)=(RMAX(J)-RMIN(J))
     +               +(VMAX(J)-VMIN(J))
     &               +(BMAX(J)-BMIN(J)) 
            CLASVO(J)=J
208       CONTINUE
          CALL HEAPI2(DIAGON,CLASVO,NBBLOC)
          MANQUE=.FALSE.
        ENDIF
        M=NBBLOC
        I=0
        ICOMPT=1
60      CONTINUE
        IF(ICOMPT.LE.RANG)THEN
          IF(MANQUE)THEN
            I=I+1
          ELSE
            IF(DIAGON(M).EQ.0)GOTO 32
            I=CLASVO(M)
            M=M-1
          ENDIF
C         DIVISION DU BLOC 1
C         RECHERCHE DE LA PLUS GRANDE DIMENTION
          R=RMAX(I)-RMIN(I)
          V=VMAX(I)-VMIN(I)
          B=BMAX(I)-BMIN(I)
          IF(R.EQ.0.AND.V.EQ.0.AND.B.EQ.0)GOTO 110
          IF(R.GE.V)THEN
            IF(R.GE.B)THEN
              DMAX=1
            ELSE
              DMAX=3
            ENDIF
          ELSE
            IF(V.GE.B)THEN
              DMAX=2
            ELSE
              DMAX=3
            ENDIF
          ENDIF
          WEIGHT=0
C         CALCUL DE L'HISTOGRAMME SUIVANT CETTE DIMENTION
          DO 209 J=1,MXBARY
            HISTO(J)=0
209       CONTINUE
          J=TETE(I)
          GOTO(1,2,3)DMAX
1           CONTINUE
            IF(J.NE.0)THEN
              RI=(MXBARY-1)*(X(J)-XMI)/(XMA-XMI)+1
              HISTO(RI)=HISTO(RI)+1
              WEIGHT=WEIGHT+1
              J=CHAINE(J)
              GOTO 1
            ENDIF
            GOTO 4
2           CONTINUE 
            IF(J.NE.0)THEN
              VI=(MXBARY-1)*(Y(J)-YMI)/(YMA-YMI)+1
              HISTO(VI)=HISTO(VI)+1
              WEIGHT=WEIGHT+1
              J=CHAINE(J)
              GOTO 2
            ENDIF
            GOTO 4
3           CONTINUE 
            IF(J.NE.0)THEN
              BI=(MXBARY-1)*(Z(J)-ZMI)/(ZMA-ZMI)+1
              HISTO(BI)=HISTO(BI)+1
              WEIGHT=WEIGHT+1
              J=CHAINE(J)
              GOTO 3
            ENDIF
4         CONTINUE
C         DIVISION DU BLOC SUIVANT L'HISTOGRAMME
          WEIGHT=WEIGHT/2
          GOTO(13,14,15)DMAX
13          CONTINUE
            K=RMIN(I)
            GOTO 16
14          CONTINUE
            K=VMIN(I)
            GOTO 16
15          CONTINUE
            K=BMIN(I)
16        CONTINUE
          KMIN=K+1
          W=0
5         CONTINUE
          IF(W.LE.WEIGHT)THEN
            K=K+1
            W=W+HISTO(K)
            GOTO 5
          ENDIF
          IF(K.LE.KMIN)K=K+1
C         REINITIALISATION DES PARAMETRES DU BLOC DIVISE
          RMAX(I)=0
          VMAX(I)=0
          BMAX(I)=0
          RMIN(I)=MXBARY
          VMIN(I)=MXBARY
          BMIN(I)=MXBARY
          NBBLOC=NBBLOC+1
C         MISE A JOUR DES CHAINAGES
C         RECOMPACTAGE DES BLOCS ECLATES
          J=TETE(I)
          TETE(I)=0
          TETE(NBBLOC)=0
6         CONTINUE
          IF(J.NE.0)THEN
            NEXT=CHAINE(J)
            RI=(MXBARY-1)*(X(J)-XMI)/(XMA-XMI)
            VI=(MXBARY-1)*(Y(J)-YMI)/(YMA-YMI)
            BI=(MXBARY-1)*(Z(J)-ZMI)/(ZMA-ZMI)
            GOTO(7,8,9)DMAX
7             CONTINUE
              VAR=RI+1
              GOTO 11
8             CONTINUE
              VAR=VI+1
              GOTO 11
9             CONTINUE
              VAR=BI+1
11          CONTINUE
            IF(VAR.GE.K)THEN
              CHAINE(J)=TETE(NBBLOC)
              TETE(NBBLOC)=J
              RMAX(NBBLOC)=MAX(RMAX(NBBLOC),RI)
              VMAX(NBBLOC)=MAX(VMAX(NBBLOC),VI)
              BMAX(NBBLOC)=MAX(BMAX(NBBLOC),BI)
              RMIN(NBBLOC)=MIN(RMIN(NBBLOC),RI)
              VMIN(NBBLOC)=MIN(VMIN(NBBLOC),VI)
              BMIN(NBBLOC)=MIN(BMIN(NBBLOC),BI)
            ELSE
              CHAINE(J)=TETE(I)
              TETE(I)=J
              RMAX(I)=MAX(RMAX(I),RI)
              VMAX(I)=MAX(VMAX(I),VI)
              BMAX(I)=MAX(BMAX(I),BI)
              RMIN(I)=MIN(RMIN(I),RI)
              VMIN(I)=MIN(VMIN(I),VI)
              BMIN(I)=MIN(BMIN(I),BI)
            ENDIF
            J=NEXT
            GOTO 6
          ENDIF
110       CONTINUE
          ICOMPT=ICOMPT+1
          GOTO 60
        ENDIF
        RANG=RANG*2
202   CONTINUE
C     
C     CALCUL DES BARY_CENTRES
C
100   CONTINUE
      DO 203 I=1,NBBARY
        J=TETE(I)
        WEIGHT=0
12      CONTINUE
        IF(J.NE.0)THEN
          BX(I)=BX(I)+X(J)
          BY(I)=BY(I)+Y(J)
          BZ(I)=BZ(I)+Z(J)
          WEIGHT=WEIGHT+1
          K=J
          J=CHAINE(J)
          CHAINE(K)=I
          GOTO 12
        ENDIF
        BX(I)=BX(I)/WEIGHT
        BY(I)=BY(I)/WEIGHT
        BZ(I)=BZ(I)/WEIGHT
203   CONTINUE
      END
