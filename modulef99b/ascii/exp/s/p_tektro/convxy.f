      SUBROUTINE CONVXY(IX,IY,NC,BUFFER)
C
C CONVERSION D'UNE PAIRE DE COORDONNEES EN UNE CHAINE DE CARACTERES
C POUR TEKTRO 4107
      SAVE IXYEO, IYHO, IYLO, IXHO, IXLO
C
      CHARACTER*(*) BUFFER
C
      DATA IXYEO, IYHO, IYLO, IXHO, IXLO / 5 * -1 /
C
C
C   IXE = MOD(IX,4)
C
      IXE  = IX - IX/4*4
C
C   IYE = MOD(IY,4)
C
      IYE  = IY - IY/4*4
      IXYE = IXE + 4*IYE + 96
C
C   IXL = MOD(IX,128)/4 + 64
C
      IXL = (IX - IX/128*128)/4 + 64
C
C   IXH = IX/128 + 32
C
      IXH = IX/128 + 32
C
C   IYL = MOD(IY,128)/4 + 96
C
      IYL = (IY - IY/128*128)/4 + 96
C
C   IYH = IY/128 + 32
C
      IYH = IY/128 + 32
C
C    ENVOI DU HI-Y
C
      IF (IYH .NE. IYHO) THEN
         BUFFER(1:1) = CHAR(IYH)
         IYHO = IYH
         ICAR = 2
      ELSE
         ICAR = 1
      END IF
C
C    ENVOI DE L'EXTRA, DE LO-Y ET DE HI-X
C
      IF (IXYE .NE. IXYEO) THEN
         BUFFER(ICAR:ICAR) = CHAR(IXYE)
         ICAR  = ICAR + 1
         BUFFER(ICAR:ICAR) = CHAR(IYL)
         ICAR  = ICAR + 1
         IXYEO = IXYE
         IYLO  = IYL
         IF (IXH .NE. IXHO) THEN
            BUFFER(ICAR:ICAR) = CHAR(IXH)
            ICAR = ICAR + 1
            IXHO = IXH
         END IF
      ELSE
         IF (IXH .NE. IXHO) THEN
            BUFFER(ICAR:ICAR) = CHAR(IYL)
            ICAR  = ICAR + 1
            BUFFER(ICAR:ICAR) = CHAR(IXH)
            ICAR  = ICAR + 1
            IYLO  = IYL
            IXHO  = IXH
         ELSE IF (IYL .NE. IYLO) THEN
            BUFFER(ICAR:ICAR) = CHAR(IYL)
            ICAR  = ICAR + 1
            IYLO  = IYL
         END IF
      END IF
C
C    ENVOI DU LO-X
C
      BUFFER(ICAR:ICAR) = CHAR(IXL)
      IXLO = IXL
      NC   = ICAR
C
      END
