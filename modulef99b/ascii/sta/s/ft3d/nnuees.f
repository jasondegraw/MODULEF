      SUBROUTINE NNUEES(X,Y,Z,N,BX,BY,BZ,NBBARY,CHAINE)
      INTEGER N,NBBARY
      REAL X(N),Y(N),Z(N),BX(NBBARY),BY(NBBARY),BZ(NBBARY)
      INTEGER CHAINE(N)
C    
C     EN ENTREE N POINTS X,Y,Z 
C               ET NBBARY BARY_CENTRES INITIAUX BX,BY,BZ
C     EN SORTIE LES NBBARY BARY_CENTRES TROUVES  BX,BY,BZ
C        CHAINE(I) POINTE SUR LE BARY_CENTRE AUQUEL 
C                LE POINT X(I),Y(I),Z(I) APPARTIENT

      INTEGER MXBARY
      PARAMETER(MXBARY=256)
      REAL INFINI
      PARAMETER(INFINI=1.E+30)
C     ANCIENT BARY_CENTRE
      REAL AX(MXBARY),AY(MXBARY),AZ(MXBARY)
      INTEGER NN(MXBARY)
      REAL IX,IDX,ID
      INTEGER I,J,K,L,M,NBITER,IM,NNN,ICLAS
      REAL D
C     CLASSES VVIDE
      LOGICAL VVIDE

      call wchars('                     NUEES')
      IF(NBBARY.GT.MXBARY)THEN
        call wchari(nbbary,'TROP DE BARY_CENTRE')                       #FR
C       call wchari(nbbary,'TOO MANY BARY_CENTER')                      #GB
        RETURN
      ELSEIF(N.LE.NBBARY)THEN
        call wchars('ON DEMANDE ')                                      #FR
        call wchari(NBBARY,' BARY_CENTRES ET ON A SEULEMENT')           #FR
C       call wchars('YOU ASK FOR ')                                     #GB
C       call wchari(NBBARY,' BARY_CENTERS AND YOU ONLY HAVE')           #GB
        call wchari(N,' POINTS ?')
        DO 201 I=1,N
          BX(I)=X(I)
          BY(I)=Y(I)
          BZ(I)=Z(I)
          CHAINE(I)=I
201     CONTINUE
        DO 202 I=N+1,NBBARY
          BX(I)=0.
          BY(I)=0.
          BZ(I)=0.
          CHAINE(I)=0
202     CONTINUE
        RETURN
      ENDIF
C     INIT DES ANCIENTS BARY_CENTRES
      DO 203 I=1,NBBARY
        AX(I)=BX(I)
        AY(I)=BY(I)
        AZ(I)=BZ(I)
203    CONTINUE
C      call wchars(nbbary,'NOMBRE DE CLASSES INITIALISEES')
C     GRANDE BOUCLE D'ITERATION
      NBITER=0
9999  CONTINUE
      NBITER=NBITER+1
      print*,'*************************** ITERATION: ',nbiter
C     RAZ DES NOUVEAUX BARY_CENTRES
      DO 204 I=1,NBBARY
         BX(I)=0.
         BY(I)=0.
         BZ(I)=0.
         NN(I)=0 
204   CONTINUE
C
C
C      call wchars('POUR TOUS LES POINTS DE L''IMAGE:')
      DO 205 I=1,N
          IDX=INFINI
          L=0
C         POUR TOUS LES ANCIENTS BARY_CENTRES
          DO 207 K=1,NBBARY
            IX=(X(I)-AX(K))**2+(Y(I)-AY(K))**2+(Z(I)-AZ(K))**2
C           ON GARDE LE BARY_CENTRE LE PLUS PROCHE DU POINT
            IF(IX.LT.IDX)THEN
              L=K
              IDX=IX
            ENDIF
207       CONTINUE
C
          IF(L.EQ.0)THEN
            call wchari(i,
     +            'NUEES PAS PU TROUVE DE BARYCENTRE POUR CE POINT')    #FR
C    +            'NUEES CAN NOT FIND ANY BARY CENTER FOR THAT POINT')  #GB
            CHAINE(I)=0
            STOP 'NUEES'
          ENDIF
C
C         ON AFFECT LE POINT A LA CLASSE L DES NOUVEAUX BARY_CENTRES
C                             ( LE PLUS PROCHE)
C         LE IEME POINT DE L'IMAGE INDEX LES POINTS PAR L
          CHAINE(I)=L                                            
          BX(L)=BX(L)+X(I)
          BY(L)=BY(L)+Y(I)
          BZ(L)=BZ(L)+Z(I)
          NN(L)=NN(L)+1
205   CONTINUE
C
C      call wchars('CALCUL DES NOUVEAUX BARY_CENTRES')
      DO 206 K=1,NBBARY
        IF(NN(K).NE.0)THEN
          BX(K)=BX(K)/NN(K)
          BY(K)=BY(K)/NN(K)
          BZ(K)=BZ(K)/NN(K)
        ENDIF
206   CONTINUE
C
C      call wchars('TESTE SI CLASSE VIDE?')
      VVIDE=.FALSE.
      DO 210 K=1,NBBARY
        IF(NN(K).EQ.0)THEN
7         CONTINUE
C         K EST UNE CLASSE VIDE
          VVIDE=.TRUE.
C         ON CHOISI LA CLASSE DE PLUS GRAND NOMBRE D'ELEMENTS
          IM=0
          L=1
          DO 208 M=1,NBBARY
            IF(NN(M).GE.IM)THEN
              L=M
              IM=NN(L)
            ENDIF
208       CONTINUE
          IF(IM.LE.2)THEN
C            ON NE PEUT COUPER LA CLASSE
             BX(K)=0.
             BY(K)=0.
             BZ(K)=0.
             VVIDE=.FALSE.
             call wchari(k,'  CLASSE VIDE ')                            #FR
C            call wchari(k,'  EMPTY CLUSTER ')                          #GB
             GOTO 6
          ENDIF
          print*,' CLASSE VIDE ',K,' :ON COUPE EN DEUX LA CLASSE '      #FR
     +          ,L,' AYANT ',NN(L),' ELEMENTS'                          #FR
c         print*,' EMPTY CLUSTER ',K,' :WE CUT IN TWO THE CLUSTER '     #GB
c    +          ,L,' WITH ',NN(L),' ELEMENTS'                           #GB
C         ON AFFECT A K ET L 2 POINTS DISTINCTS DE L
          NNN=NN(L)/2
          NN(L)=NNN
          NN(K)=NNN
          ICLAS=1
          DO 209 I=1,N
            IF(CHAINE(I).EQ.L)THEN
              IF(ICLAS.EQ.1)THEN
                BX(K)=X(I)
                BY(K)=Y(I)
                BZ(K)=Z(I)
                CHAINE(I)=K
                ICLAS=ICLAS+1
              ELSE
                CHAINE(I)=0
                BX(L)=X(I)
                BY(L)=Y(I)
                BZ(L)=Z(I)
              ENDIF
              IDX=ABS(BX(K)-BX(L))+ABS(BY(K)-BY(L))+ABS(BZ(K)-BZ(L))
              IDX=IDX/(ABS(BX(L))+ABS(BY(L))+ABS(BZ(L)))
              IF(IDX.GT.1.E-6)GOTO 6
            ENDIF
209       CONTINUE
          print*,'LA CLASSE',l,'N"A PAS PU ETRE COUPER '                #FR
c         print*,'CLUSTER',l,'HAS NOT BEEN CUT '                        #GB
          NN(L)=1
          NN(K)=0
          GOTO 7
        ENDIF
6       CONTINUE
210   CONTINUE
C
C      call wchars('NOUVEAUX DANS ANCIENS')
      IDX=0.
      DO 211 K=1,NBBARY
        ID=(AX(K)-BX(K))**2+(AY(K)-BY(K))**2+(AZ(K)-BZ(K))**2
        IDX=MAX(IDX,ID)
        AX(K)=BX(K)
        AY(K)=BY(K)
        AZ(K)=BZ(K)
211   CONTINUE
C
      D=SQRT(IDX)
C     ITERATION SUIVANTE
C     TESTE POUR ITERATION SUIVANTE
      IF(D.GT.SQRT(FLOAT(NBITER))+1. .OR. VVIDE)THEN
        IF(VVIDE)THEN
          call wchars('IL Y A EU DES CLASSES VIDES : ON ITERE')         #FR
C         call wchars('EMPTY CLUSTER : WE ITERATE')                     #GB
        ENDIF
        call wcharr(d,'DEPLACEMENT MAXIMUM DES BARY CENTRES')           #FR
C       call wcharr(d,'MAXIMUM DISPLACEMENT OF THE BARY CENTERS')       #GB
        GOTO 9999
      ENDIF
      call wcharr(d,'DEPLACEMENT MAXIMUM DES BARY CENTRES')             #FR
C     call wcharr(d,'MAXIMUM DISPLACEMENT OF THE BARY CENTERS')         #GB
      END
