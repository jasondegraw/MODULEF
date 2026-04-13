c---------------------------------------------------------------
      SUBROUTINE DECODE(BUF,X)
      character*(*)BUF
C     VERSION 32 BITS
C     TRANSFORME LA CHAINE DE CARACTERE IBUF EN NOMBRE FLOTTANT X
C     LE DELIMITEUR DE FIN DE CHAINE EST NIMPORTE QUEL CARAC
C     AUTRE QU'UN CHIFFRE ,QU'UN SIGNE
C     QUE LA LETTRE E
      INTEGER SIGNE,SIGNEX,EXP
      character*1 EBCDIC,PLUS,MOINS,E,BLANC,ZERO,NEUF,POINT,emag
      data ebcdic,plus,moins,e,blanc,zero,neuf,point,emag
     &/'0','+','-','e',' ','0','9','.','E'/
c
      EXP=0
      X=0.
      I=1
      SIGNE=1
      SIGNEX=1
C     ELIMINE BLANCS DE TETE
1     CONTINUE
      IF(BUF(I:I).NE.BLANC)GOTO 2
      I=I+1
      GOTO 1
2     CONTINUE
      IF(BUF(i:I).NE.MOINS) GOTO 3
      SIGNE=-SIGNE
      I=I+1
      GOTO 2
3     CONTINUE
      IF(BUF(I:i).NE.PLUS)GOTO 4
      I=I+1
      GOTO 2
C     ICI ON N'A PLUS DE SIGNE
4     CONTINUE
C     CAS DE L'EXPOSANT SEUL
      IF(BUF(I:i).EQ.E.or.buf(i:i).eq.emag)X=1.
5     CONTINUE
      IF(buF(i:i).GE.ZERO.AND.buf(i:i).LE.NEUF)GOTO 100
      IF(buf(i:i).EQ.POINT)GOTO 200
      IF(buf(i:i).EQ.E)GOTO 300
C     DELIMITEUR DE FIN
999   CONTINUE
      IF(SIGNE.EQ.1)RETURN
      X=-X
      RETURN
100   CONTINUE
C      OUTPUT 'CHIFFRE'
      X=X*10.+FLOAT(ichar(buf(i:i))-ichar(EBCDIC))
      I=I+1
      GOTO 5
200   CONTINUE
C     OUTPUT 'POINT'
C     POINT
      I=I+1
      N=1
400   CONTINUE
      IF(buf(i:i).GE.ZERO.AND.buf(i:i).LE.NEUF)GOTO 1000
      IF(buf(i:i).EQ.E)GOTO 300
      GOTO 999
1000  CONTINUE
C     OUTPUT 'CHIFFRE'
      X=X+FLOAT(ichar(buf(i:i))-ichar(EBCDIC))/10.**N
C     J=buf(i:i)-EBCDIC
C     OUTPUT J,N
      I=I+1
      N=N+1
      GOTO 400
300   CONTINUE
C     OUTPUT 'EXP'
      I=I+1
301   CONTINUE
      IF(buf(i:i).NE.BLANC)GOTO 302
      I=I+1
      GOTO 301
302   CONTINUE
      IF(buf(i:i).NE.MOINS)GOTO 303
      SIGNEX=-SIGNEX
      I=I+1
      GOTO 302
303   CONTINUE
      IF(buf(i:i).NE.PLUS)GOTO 500
      I=I+1
      GOTO 302
500   CONTINUE
      IF(buf(i:i).GE.ZERO.AND.buf(i:i).LE.NEUF)GOTO 2000
C     FIN DE L'EXPOSANT
C     BORNE SUP DE L'EXPOSANT = 75
      IF(EXP.GT.75)EXP=75
      IF(SIGNEX.NE.1)EXP=-EXP
      X=X*10.**EXP
      GOTO 999
2000  CONTINUE
C     OUTPUT 'CHIFFRE'
      EXP=EXP*10+(ichar(buf(i:i))-ichar(EBCDIC))
      I=I+1
      GOTO 500
      END
