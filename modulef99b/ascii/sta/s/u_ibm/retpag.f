      SUBROUTINE RETPAG(IUNIT,NUMENR,BUF,LPAGE,NBPAGE)
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : Sous programme non portable permettant de balayer un fichier en
C ----  access direct jusqu'a la fin du fichier ( VERSION IBM VM/CMS).
C       ATTENTION il n'y a aucune verification du type d'erreur
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C MOTIVATION : sous UNIX la fin de fichier est repere par l'option
C ----------   END = , alors que sous MULTICS les options REC = , et
C              END = sont incompatibles.
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C EN ENTREE  :
C ----------
C    IUNIT  : numero d'etiquette logique,
C    NUMENR : numero de l'enregistrement a lire.
C             Si NUMENR<0 on balaye le fichier pour retourner le nombre
C             de la page de celui ci sinon on lit l'enregistrement
C             numreng dans le buffer BUF.
C    LPAGE  : longueur de tableau BUF
C EN SORTIE :
C -----------
C    BUF    : contenu de l'enregistrement si NUMREN>0, vide sinon,
C    NBPAGE : nombre de page si numero<=0, vide sinon.
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C AUTHOR: E.PRIOLO            - O.G.S. -  TRIESTE, ITALIA     14.06.1988
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      IMPLICIT INTEGER (A-Z)
      REAL BUF(LPAGE)
      LOGICAL OPN
      CHARACTER DDNAME*7, FILEID*20
*
*--- Initialize buffer to 0. ...
      DO 8 I=1,LPAGE
         BUF(I)=0.
    8 CONTINUE
      INQUIRE(IUNIT,OPENED=OPN,NAME=DDNAME)
      IF (OPN .OR. DDNAME.NE.'       ') THEN
*------ Buffer reading ...
         IF (NUMENR.GT.0) THEN
            READ(IUNIT,REC=NUMENR,ERR=150,IOSTAT=IOS) BUF
            RETURN
  150       IF (IOS.EQ.232) THEN
               WRITE(IINFO('CONSOLE'),*)
     .            'Attempt to read direct access file on unit', IUNIT,
     .            'with the record number',NUMENR,'greater than the',
     .            'real extension of the file.'
            ELSE
               WRITE(IINFO('CONSOLE'),*)
     .            'I/O ERROR ON UNIT', IUNIT
            ENDIF
            CALL TILT
            STOP 'SUBROUTINE RETPAG'
*------ Total number of record inquiring ...
         ELSE
            CALL CMSFIL(DDNAME,FILEID(1:8),FILEID(10:17),
     .         FILEID(19:20))
            CALL QALLOC(FILEID,RECFM,RECL,NBPAGE,NBLOKS,CMSRC)
         ENDIF
      ELSE
         WRITE(IINFO('CONSOLE'),*)
     .      'RETPAG >  UNIT ', IUNIT, 'NOT CONNECTED.'
         NBPAGE=0
      ENDIF
*
      RETURN
      END
