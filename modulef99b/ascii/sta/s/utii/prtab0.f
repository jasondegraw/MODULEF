      SUBROUTINE PRTAB0 (M,X,D,NOM,LG,ITYPE,IADRES,IMPRE)
C ----------------------------------------------------------------------
C    BUT : IMPRIMER UN TABLEAU NOM DE LONGUEUR LG, DE TYPE ITYPE,
C          D'ADRESSE IADRES
C ----------------------------------------------------------------------
C      M,X,D SONT LE MEME SUPER TABLEAU CONTENANT LE TABLEAU NOM
C ----------------------------------------------------------------------
C     INRIA   HECHT FREDERIC 1985
C ----------------------------------------------------------------------
      CHARACTER NOM*(*),NOM256*256,CI*2,FMTI*50,KU*4
      INTEGER M(*),NBLIG(10)
      REAL X(*)
      DOUBLE PRECISION D(*),XINFI,DMIN,DMAX
      DATA KU/'----'/
      DATA XINFI/1.D36/
      DATA NBLIG/5,10,15,20,30,40,50,60,80,100/
      IF( IMPRE.EQ.0) RETURN
      IOUT  = IINFO('I')
      NBCOL = 79
      IMPR=IABS(IMPRE)
      IMPR=MIN(10,IMPR)
      NBL=NBLIG(IMPR)
      IF(IMPR.EQ.10) NBL=LG
      IF( ITYPE.GT.7.OR.ITYPE.LT.0) GOTO 9999
      IT=ITYPE+1
      WRITE (IOUT,1000) NOM,LG,IADRES
 1000 FORMAT (/' IMPRESSION DU TABLEAU ',A16,' DE LONGUEUR ',I10,
     +' D''ADRESSE ',I10)
      LL=NBCOL-12
      GOTO (10,20,30,40,50,60,70,80) IT
   10 CONTINUE
C  S.D
      WRITE (IOUT,100)
  100 FORMAT(' QUI EST UN DESCRIPTEUR DE S.D QUI EST FORME DES '
     +,'TABLEAUX SUIVANTS :')
      NBTAB=M(1)
      K=3
      WRITE (IOUT,101) (KU,J=1,K+K)
  101 FORMAT(' ---------',100(A4))
      II=2
      DO 11 I=1,MIN(LG,NBTAB)
       CALL INTCHA (M(II+1),NOM256,NBC)
       WRITE (IOUT,102) I,NOM256(1:NBC)
       II=M(II)+1
   11 CONTINUE
   12 WRITE (IOUT,101) (KU,J=1,K+K)
  102  FORMAT( ' | ',I5,' | ',A16)
      GOTO 999
   20 CONTINUE
      WRITE (IOUT,200)
  200 FORMAT(' D''ENTIERS')
      IMN=M(1)
      IMX=M(1)
      DO 205 I=2,LG
       IMN=MIN(IMN,M(I))
       IMX=MAX(IMX,M(I))
  205 CONTINUE
      WRITE (IOUT,*) ' LE MIN = ',IMN,' , LE MAX = ',IMX
      XMX=MAX(FLOAT(IMX),FLOAT(-IMN)*10,2.)
      IDG=INT(LOG10(XMX)) + 1
      L=IDG+3
      K=LL/L
      NBLIGN=NBL*K+1
      K=MAX(1,K)
      WRITE (IOUT,'(1X,255A1)') ('-',I=1,9),(('-',I=1,L),J=1,K)
      WRITE (CI,'(I2)') IDG
      FMTI='('' | '',I5,'' | '',50(I'//CI//','' | ''))'
      K1=K-1
      DO 21 I=1,LG,K
       IF(I.GT.NBLIGN) GOTO 22
       II=MIN(LG,I+K1)
       WRITE (IOUT,FMTI) I,(M(J),J=I,II)
   21 CONTINUE
  202 FORMAT(' | ',I5,' | ',50(I11,' | '))
   22 CONTINUE
      WRITE (IOUT,'(1X,255A1)') ('-',I=1,9),(('-',I=1,L),J=1,K)
      GOTO 999
   30 CONTINUE
      WRITE (IOUT,300)
  300 FORMAT(' DE REELS SIMPLE PRECISION')
      XMAX=-XINFI
      XMIN=XINFI
      DO 35 I=1,LG
      XMAX=MAX(XMAX,X(I))
      XMIN=MIN(XMIN,X(I))
   35 CONTINUE
      WRITE (IOUT,305) XMIN,XMAX
  305 FORMAT(' LE MIN = ',1PE13.6,' LE MAX = ',1PE13.6/)
      L=16
      K=LL/L
      NBLIGN=NBL*K+1
      K=MAX(1,K)
      WRITE (IOUT,101) (KU,J=1,K*4)
      K1=K-1
      DO 31 I=1,LG,K
       IF(I.GT.NBLIGN) GOTO 32
       II=MIN(LG,I+K1)
       WRITE (IOUT,302) I,(X(J),J=I,II)
   31 CONTINUE
  302 FORMAT(' | ',I5,' | ',132(1PE13.6,' | '))
   32 CONTINUE
      WRITE (IOUT,101) (KU,J=1,K*4)
      GOTO 999
   40 CONTINUE
      WRITE (IOUT,400)
  400 FORMAT(' DE LOGIQUES')
      L=4
      K=LL/L
      NBLIGN=NBL*K+1
      K=MAX(1,K)
      WRITE (IOUT,101) (KU,J=1,K)
      K1=K-1
      DO 41 I=1,LG,K
       IF(I.GT.NBLIGN) GOTO 42
       II=MIN(LG,I+K1)
       WRITE (IOUT,402) I,(X(J),J=I,II)
   41 CONTINUE
  402 FORMAT(' | ',I5,' | ',132(L1,' | '))
   42 CONTINUE
      WRITE (IOUT,101) (KU,J=1,K)
      GOTO 999
   50 CONTINUE
      WRITE (IOUT,500)
  500 FORMAT(' DE CARACTERES ')
      L=5
      K=LL/L
      NBLIGN=NBL*K+1
      K=MAX(1,K)
      WRITE (IOUT,501) (KU,KU,I=1,K)
  501 FORMAT(' ---------',100(A4,A1))
      K1=K-1
      DO 51 I=1,LG,K
       IF(I.GT.NBLIGN) GOTO 52
       II=MIN(LG,I+K1)
       WRITE (IOUT,502) I,(X(J),J=I,II)
   51 CONTINUE
  502 FORMAT(' | ',I5,' | ',100(A4,1X))
   52 CONTINUE
      WRITE (IOUT,501) (KU,KU,I=1,K)
      GOTO 999
   60 CONTINUE
      LGG=LG/2
      WRITE (IOUT,600)LGG
  600 FORMAT(' DE REEL DOUBLE PRECISION ( LE NOMBRE DE REEL EST :'
     +,I10,' )')
      DMAX=-XINFI
      DMIN=XINFI
      DO 65 I=1,LGG
      DMIN=MIN(DMIN,D(I))
      DMAX=MAX(DMAX,D(I))
   65 CONTINUE
      WRITE (IOUT,605) DMIN,DMAX
  605 FORMAT(' LE MIN = ',E21.15,' LE MAX = ',E21.15)
      L=24
      K=LL/L
      NBLIGN=NBL*K+1
      K=MAX(1,K)
      WRITE (IOUT,101) (KU,J=1,6*K)
      K1=K-1
      DO 61 I=1,LGG,K
       IF(I.GT.NBLIGN) GOTO 62
       II=MIN(LGG,I+K1)
       WRITE (IOUT,602) I,(D(J),J=I,II)
   61 CONTINUE
  602 FORMAT(' | ',I5,' | ',50(E21.15,' | '))
   62 CONTINUE
      WRITE (IOUT,101) (KU,J=1,6*K)
      GOTO 999
   70 CONTINUE
      WRITE (IOUT,700)
  700 FORMAT(' DE COMPLEXES SIMPLE PRECISION ')
      L=32
      K=LL/L
      NBLIGN=NBL*K+1
      K=MAX(2,K)
      K=(K/2)*2
      WRITE (IOUT,101) (KU,J=1,K*8)
      K1=K-1
      DO 71 I=1,LG,K
       IF(I.GT.NBLIGN) GOTO 72
       II=MIN(LG,I+K1)
       WRITE (IOUT,702) I,(X(J),J=I,II)
   71 CONTINUE
  702 FORMAT(' | ',I5,' | ',20(1PE13.6,' +I ',1PE13.6,' | '))
   72 CONTINUE
      WRITE (IOUT,101) (KU,J=1,K*8)
      GOTO 999
   80 CONTINUE
  999 CONTINUE
      WRITE (IOUT,1001) NOM
 1001 FORMAT(/' FIN IMPRESSION DU TABLEAU ',A16/)
      RETURN
 9999 WRITE (IOUT,9998) ITYPE
 9998 FORMAT( ' TYPE DU TABLEAU INCONNU ( ',I10,' )')
      END
