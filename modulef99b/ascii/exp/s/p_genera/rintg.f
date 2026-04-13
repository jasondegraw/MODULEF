      SUBROUTINE RINTG(TXT,VAL,VMIN,VMAX)
      CHARACTER*(*) TXT
      INTEGER VAL,VMIN,VMAX
C     IMPRIME LA CHAINE TXT ET ENTRE VAL COMPRIS ENTRE VMIN ET VAMX
C     IN:
C       TXT*(*), VMIN, VMAX
C    OUT:
C       VAL
C==================================================================
      INTEGER LECT,IMPR
      INTEGER VVAL,J,K
      CHARACTER*255 BUF
      INTEGER IINFO,LONGG
      DOUBLE PRECISION DECOD
      EXTERNAL IINFO,LONGG,DECOD
c    ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
 
c      call gdebug(txt)
 
      LECT=IINFO('L')
      IMPR=IINFO('I')
1     CONTINUE
      WRITE(IMPR,*)TXT
      WRITE(IMPR,*)' {',VMIN,' ...',VMAX,
     +     '}   (RC) ===> Par defaut:'                                  #FR
c    +     '}   (RC) ===> By default:'                                  #GB
     +              ,VAL,' ?? '
      BUF=' '
      READ(LECT,'(A)',ERR=3,END=5)BUF
      J=INDEX(BUF,'!')
      IF(J.NE.0)THEN
        BUF(J:)=' '
      ENDIF
      J=LONGG(BUF)
      IF(J.LE.0)THEN
        VVAL=VAL
      ELSE
        VVAL=DECOD(BUF(1:J),K)
        IF(K.NE.0)THEN
          WRITE(IMPR,*)
     +       'MAUVAISE SYNTAXE pour un entier: "'                       #FR
c    +       'WRONG SYNTAX for a integer: "'                            #GB
     +       ,BUF(1:J),'"'
          WRITE(IMPR,*)
     +       '   EN LECTURE sur l''etiquette:'                          #FR
c    +       '   DURING READ on label:'                                 #GB
     +       ,LECT
     +        ,'   RECOMMENCEZ!'                                        #FR
c    +        ,'   RETRY!'                                              #GB
          GOTO 1
        ENDIF
      ENDIF
      IF(VVAL.LT.VMIN.OR.VVAL.GT.VMAX)THEN
        WRITE(IMPR,*)
     +   'Valeur erronee, elle doit etre comprise entre'                #FR
c    +   'Wrong value, it should be between'                            #GB
     +   ,VMIN,
     +   ' et'                                                          #FR
c    +   ' and'                                                         #GB
     +   ,VMAX
     +   ,' on a lu:'                                                   #FR
c    +   ,' we read:'                                                   #GB
     +   ,VVAL
        WRITE(IMPR,*)
     +     ' RECOMMENCEZ!'                                              #FR
c    +     ' RETRY!'                                                    #GB
        GOTO 1
      ENDIF
      VAL=VVAL
      RETURN
 
3     CONTINUE
C      ERR
       WRITE(IMPR,*)
     +     'ERREUR DE LECTURE sur l''etiquette:'                        #FR
c    +     'ERROR DURING READ on label:'                                #GB
     +     ,LECT
     +     ,' RECOMMENCEZ!'                                             #FR
c    +     ,' RETRY!'                                                   #GB
       GOTO 1
5     CONTINUE
C      END
       WRITE(IMPR,*)
     +     'RINTG:END OF FILE sur l''etiquette:'                        #FR
c    +     'RINTG:END OF FILE on label:'                                #GB
     +     ,LECT,' STOP'
       STOP  'RINTG:END OF FILE'
      END
