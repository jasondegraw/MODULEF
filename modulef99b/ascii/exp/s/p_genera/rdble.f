      SUBROUTINE RDBLE(TXT,VAL,VMIN,VMAX)
      DOUBLE PRECISION VAL,VMIN,VMAX
      CHARACTER*(*) TXT
C     IMPRIME LA CHAINE TXT ET ENTRE VAL COMPRIS ENTRE VMIN ET VAMX
C     IN:
C       TXT*(*), VMIN, VMAX
C    OUT:
C       VAL
C==================================================================
      INTEGER LECT,IMPR
      DOUBLE PRECISION VVAL
      INTEGER J,K
      CHARACTER*255 BUF
      EXTERNAL IINFO,LONGG,DECOD
      INTEGER IINFO,LONGG
      DOUBLE PRECISION  DECOD
c    cccccccccccc include des parameters definissants les textes
c       cccccccccccc
      character*25 txt1
      character*48 txt2
      character*3 txt3
      character*10 txt4
      character*80 txt5
      character*40 txt6
      character*80 txt7
      character*40 txt8

      parameter (txt1='(RC) ===> Par defaut:"')                         #FR
c     parameter (txt1='(RC) ===> By default:"')                         #GB
      parameter (txt2='Valeur erronee, elle doit etre comprise entre')  #FR
c     parameter (txt2='Wrong value, it should be between')              #GB
      parameter (txt3=' et')                                            #FR
c     parameter (txt3=' and')                                           #GB
      parameter (txt4=' on a lu:')                                      #FR
c     parameter (txt4=' we have read:')                                 #GB
      parameter (txt5=' RECOMMENCEZ!')                                  #FR
c     parameter (txt5=' RETRY!')                                        #GB
      parameter (txt6='ERREUR DE LECTURE sur l''etiquette:')            #FR
c     parameter (txt6='ERROR DURING READ on label:')                    #GB
      parameter (txt7='MAUVAISE SYNTAXE pour un double. Recommencez!')  #FR
c     parameter (txt7='WRONG SYNTAX for a double. Retry!')              #GB
      parameter (txt8='RREAL:END OF FILE sur l''etiquette:')            #FR
c     parameter (txt8='RREAL:END OF FILE on label:')                    #GB
c    ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
c      ccccc
 
c      call gdebug(txt)
 
      LECT=IINFO('L')
      IMPR=IINFO('I')
1     CONTINUE
      WRITE(IMPR,*)TXT
      WRITE(IMPR,*)' {',VMIN,' ...',VMAX,'}   ',txt1,VAL,' ?? '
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
          WRITE(IMPR,*)txt7
          GOTO 1
        ENDIF
      ENDIF
      IF(VVAL.LT.VMIN.OR.VVAL.GT.VMAX)THEN
        WRITE(IMPR,*)txt2,VMIN,txt3,VMAX,txt4,VVAL
        WRITE(IMPR,*)txt5
        GOTO 1
      ENDIF
      VAL=VVAL
      RETURN
3     CONTINUE
C      ERR
       WRITE(IMPR,*)txt6,LECT,txt5
       GOTO 1
5     CONTINUE
C     END
      WRITE(IMPR,*)txt8,LECT,'  STOP'
       STOP  'RDBLE:END OF FILE'
      END
