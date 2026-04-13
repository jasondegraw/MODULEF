      SUBROUTINE ENCOD(VAL,EPPS,TEXT,LTXT)
      DOUBLE PRECISION VAL,EPPS
      CHARACTER*(*) TEXT
      INTEGER LTXT
C     EN IN:
C        VAL   = VALEUR A CODER
C        EPPS  = EPSILLON RELATIF POUR SAVOIR SI VAL EST ENTIER OU REEL
C                      (VAL-INT(VAL))/VAL < EPS  ---> VAL ENTIER
C                ET POUR CALCULER LE NOMBRE MAXI DE DECIMALES A AFFICHER
C                      N= |LOG10(EPS)|
C     EN OUT                    
C        TEXT  = CODAGE DE VAL EN CARACTERES
C        LTXT = NOMBRE DE CARACTERES DE TXT
      EXTERNAL LONGG
      INTEGER LONGG
C======================================================================
      DOUBLE PRECISION EPS,RINF,DELTA
      INTEGER NBC,IV,I,K,L,L2
      CHARACTER*32 FORM,TXT,TXT2
      PARAMETER(RINF=999 999 999)

      TEXT=' '
      IF(VAL.EQ.0.)THEN
        TEXT='0 '
        LTXT=2
        RETURN
      ENDIF
      
      EPS=ABS(EPPS)
      IF(EPS.EQ.0.)EPS=1.D-8
      IF(ABS(VAL).LT.RINF .AND. ABS(VAL).GE.EPS)THEN
        IV=NINT(VAL)
C       SI LE FLOAT EST PRESQUE UN ENTIER 
        DELTA=ABS(VAL-IV)/ABS(VAL)
        IF(ABS(VAL).GT.(1.-EPS) .AND. DELTA.LT.EPS)THEN 
          NBC=LOG10(ABS(VAL)+MIN(EPS,RINF))+2
          NBC=MIN(NBC,9)
          WRITE(FORM,1)NBC
1         FORMAT('(I',I2.2,')')
          WRITE(TXT,FORM)NINT(VAL)
          LTXT=LONGG(TXT)
          IF(LTXT.EQ.1)THEN
            LTXT=LTXT+1
            TXT(LTXT:LTXT)=' '
          ENDIF
C         COMPTE DES ZERO EN FIN
          K=0
          DO I=LTXT,1,-1
            IF(TXT(I:I).EQ.'0')THEN
              K=K+1
            ELSE
              GOTO 13
            ENDIF
          ENDDO
13        CONTINUE
          IF(K.GE.3)THEN
            TXT(LTXT-K+1:LTXT-K+1)='E'
            NBC=NINT(ABS(LOG10(FLOAT(K))))
            NBC=MAX(1,MIN(16,NBC))
            WRITE(FORM,1)NBC
            WRITE(TXT(LTXT-K+2:),FORM)K
            LTXT=LONGG(TXT)
          ENDIF
          IF(DELTA.NE.0.D0)THEN
C           ESSAI EN CODAGE EXPONENTIEL
            NBC=NINT(ABS(LOG10(EPS)))
            NBC=MAX(1,MIN(16,NBC))
            WRITE(FORM,12)NBC
12          FORMAT('(1P,G23.',I2.2,')')
            WRITE(TXT2,FORM)VAL
            L2=LONGG(TXT2)
            CALL SHORTNB(TXT2,L2) 
            IF(L2.LT.LTXT)THEN
              LTXT=L2
              TXT=TXT2
            ENDIF
          ENDIF

          LTXT=MIN(LTXT,LEN(TEXT))
          TEXT(1:LTXT)=TXT(1:LTXT)
          RETURN
        ELSEIF(ABS(VAL).GT.(1.-EPS))THEN
          NBC=NINT(ABS(LOG10(EPS)))
          NBC=MAX(1,MIN(16,NBC))
          WRITE(FORM,3)NBC
3         FORMAT('(F23.',I2.2,')')
          WRITE(TXT,FORM)VAL
        ELSE
          NBC=NINT(ABS(LOG10(ABS(VAL)*EPS)))
          NBC=MAX(1,MIN(16,NBC))
          WRITE(FORM,4)NBC
4         FORMAT('(F23.',I2.2,')')
          WRITE(TXT,FORM)VAL
        ENDIF
      ELSE
        NBC=NINT(ABS(LOG10(EPS)))
        NBC=MAX(1,MIN(16,NBC))
        WRITE(FORM,2)NBC
2       FORMAT('(1P,G23.',I2.2,')')
        WRITE(TXT,FORM)VAL
      ENDIF
      LTXT=LONGG(TXT)
      CALL SHORTNB(TXT,LTXT) 
      LTXT=MIN(LTXT,LEN(TEXT))
      TEXT(1:LTXT)=TXT(1:LTXT)
      END
c===================================================================
      SUBROUTINE SHORTNB(TXT,LTXT)
      CHARACTER*(*) TXT
      INTEGER LTXT
              
      INTEGER I,L,IV

C     SUPRIME '-0' --> '-'
202   CONTINUE
      IV=INDEX(TXT(1:LTXT),'-0')
      IF(IV.NE.0)THEN
        DO 10 I=IV+2,LTXT
          TXT(I-1:I-1)=TXT(I:I)
10      CONTINUE
        LTXT=LTXT-1
        GOTO 202
      ENDIF
101   CONTINUE  
      IV=INDEX(TXT(1:LTXT),'E')
      IF(IV.NE.0)THEN
        IV=IV-1
C       SUPRIME '0E'  --> 'E'
        IF(TXT(IV:IV).EQ.'0')THEN
          DO 11 I=IV+1,LTXT
            TXT(I-1:I-1)=TXT(I:I)
11        CONTINUE
          LTXT=LTXT-1
          GOTO 101
        ENDIF
C       SUPRIME 'E+0'  --> 'E'
        IV=INDEX(TXT(1:LTXT),'E+')
        IF(IV.NE.0)THEN
          L=1
          IF(TXT(IV+2:IV+2).EQ.'0')THEN
           L=2
          ENDIF
          DO 12 I=IV+L+1,LTXT
            TXT(I-L:I-L)=TXT(I:I)
12        CONTINUE
          LTXT=LTXT-L
        ENDIF
      ELSE
C       SUPRIME LES 0 DE FIN
100     CONTINUE
        IF(TXT(LTXT:LTXT).EQ.'0')THEN
          LTXT=LTXT-1
          GOTO 100
        ENDIF
      ENDIF

      END
