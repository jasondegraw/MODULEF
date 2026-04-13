      SUBROUTINE RCHARS(TXT,STRING,L)
      CHARACTER*(*) STRING,TXT
      INTEGER L
C     IMPRIME LA CHAINE TXT // STRING(1:L) PUIS EDITE STRING
C     IN:
C       TXT*(*), STRING(1:L) ( L>=0 )
C    OUT:
C       L
C       STRING(1:L)
C==================================================================
      CHARACTER*255 BUF
      INTEGER NUM
      INTEGER LECT,IMPR,I
      INTEGER IINFO
      EXTERNAL IINFO
 
c      call gdebug(txt)
 
      LECT=IINFO('L')
      IMPR=IINFO('I')
1     CONTINUE
      WRITE(IMPR,*)TXT
      IF(L.EQ.1.AND.STRING(1:1).NE.' ')THEN
        WRITE(IMPR,*)
     +   '(RC) ===> Par defaut:"'                                       #FR
c    +   '(RC) ===> By default:"'                                       #GB
     +   ,STRING(1:1),'"  =',ICHAR(STRING(1:1)),'  ????????'
        WRITE(IMPR,*)
     +   'Pour entrer un seul caracter sous forme decimale precedez le' #FR
     +  ,' nombre par %'                                                #FR
c    +   'To enter a single character in decimal format, preceed'       #GB
c    +  ,' the number by %'                                             #GB
        WRITE(IMPR,*)
     +    '(Pour entrer le caracter % en position 1, tapez %% )'        #FR
c    +    '(To enter the character % in position 1, enter %% )'         #GB
        BUF=' '
        READ(LECT,'(A)',ERR=3,END=5)BUF
        DO 20 I=255,1,-1
          IF(BUF(I:I).NE.' ')THEN
            L=I
            GOTO 21
          ENDIF
20      CONTINUE
        RETURN
21      CONTINUE
        IF(L.LE.2)THEN
          IF(BUF(1:1).EQ.'%')THEN
            IF(BUF(2:2).EQ.'%')THEN
              DO 22 I=1,L-1
                BUF(I:I)=BUF(I+1:I+1)
22            CONTINUE
              BUF(L:)=' '
            ELSE
              READ(BUF(2:),'(I3)')NUM
              BUF=' '
              BUF(1:1)=CHAR(NUM)
            ENDIF
          ENDIF
        ENDIF
      ELSEIF(L.NE.0)THEN
        WRITE(IMPR,*)                                                   
     +      '(RC) ===> Par defaut:"'                                    #FR
c    +      '(RC) ===> By default:"'                                    #GB
     +      ,STRING(1:L),'" ????????'
        BUF=' '
        READ(LECT,'(A)',ERR=3,END=5)BUF
      ELSE
        L=1
        STRING(1:1)=' '
        WRITE(IMPR,*)
     +      '(RC) ===> Par defaut:"'                                    #FR
c    +      '(RC) ===> By default:"'                                    #GB
     +      ,STRING(1:L),'" ????????'
        BUF=' '
        READ(LECT,'(A)',ERR=3,END=5)BUF
      ENDIF
      DO 10 I=255,1,-1
        IF(BUF(I:I).NE.' ')THEN
          L=I
          L=MIN(L,LEN(STRING))
          STRING(1:L)=BUF(1:L)
          RETURN
        ENDIF
10    CONTINUE
      RETURN
C     ERR
3     CONTINUE
       WRITE(IMPR,*)
     +       'ERREUR DE LECTURE. Recommencez!'                          #FR
c    +       'ERROR DURING READ. RETRY!'                                #GB
       GOTO 1
C     END
5     CONTINUE
       WRITE(IMPR,*)
     +      'RCHARS: END OF FILE ON STOP'                               #FR
c    +      'RCHARS: END OF FILE WE STOP'                               #GB
       STOP  'RCHARS:END OF FILE'  
      END
