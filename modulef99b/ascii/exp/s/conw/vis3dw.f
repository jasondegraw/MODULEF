       SUBROUTINE VIS3DW(M,LM,FXY)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  3D REPRESENTATION OF A FUNCTION F(X,Y) ON A RECTANGULAR GRID
C
C  1 : INTERPOLATION OF P1 FINITE ELEMENTS RESULTS
C  2 : ARRAY T(NX,NY) STORED IN A BINARY FILE
C  3 : EXTERNAL FUNCTION  ( ARG FXY)
C  4 : FUNCTION F(X,Y)=...  TYPED ON KEYBOARD
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A. MARROCCO - INRIA - AVRIL 85
C  ...................................................................
      EXTERNAL FXY
      DIMENSION M(*)
      CHARACTER*1 REPO
      PARAMETER (NBIMAX=50)
      COMMON/Z1ALIN/NBIMA,NUIMAG(NBIMAX),NUIM(NBIMAX)
      COMMON/V3DZAF/IMOD,LIMOD,JMOD,KOD
      COMMON/Z1ALF3/OBS(3),ALFA,XMASQ(6),OBSPH(3),OBDEG(3),ANGLE
      COMMON/GRILL/EX(2),EY(2),PASX,PASY,NX,NY
      COMMON/Z4ALF3/IFENTR(4),XMIN,XMAX,YMIN,YMAX
      COMMON/DREF/NLIGN,EPLEG,KREF(5,20),NBCA(5)
      COMMON/DREF2/XLEG,YLEG,HX,HY
      COMMON/F3DSIM/KTRAC,ZS(4)
C
      COMMON/ZLANG/ILANG
      COMMON/ZLANG1/FORM1,FORM2,FORM
      COMMON/KOULEU/NCAXE,NCFON,NCLEG
      CHARACTER*256 FORM
      CHARACTER*80 FORM1,FORM2
      INTEGER RVBACF(15)
C
      IDES=1
      NCAXE = 1
      NCFON = 1
      NCLEG = 1
C
C INIT
C -----
    1 CONTINUE
      CALL V3DIN(M,LM,IIN,IOUT,ISAUV,LUTTY)
C FUNCTION DEFINITION   - DEFINITION DE LA FONCTION
C --------------------------------------------------
    2 CONTINUE
      CALL V3DFXY(IIN,IOUT,ISAUV,LIMOD,M,LM,IAZ,FXY)
C GENERAL DISPLAY PARAMETERS- PARMAMETRES D AFFICHAGE G.
C ------------------------------------------------------
    3 CONTINUE
      CALL V3DAFF(IIN,IOUT,ISAUV,RVBACF)
C SPECIAL PARAMETERS  - ( COULEURS ,...)
C ---------------------------------------
    4 CONTINUE
C ??????????????????
C
      IF(NBIMA.NE.0) THEN
      IF(NUIM(IDES).NE.1) GOTO 11
      END IF
C
C DRAW
C -----
      CALL FENTR2(XMIN,XMAX,YMIN,YMAX)
      CALL CLEAN
      CALL OPENG(5)
      CALL THICK(0.7)
      CALL LIMITS(0)
      CALL THICK(0.01)
C
      IF(IMOD.EQ.1) CALL WILLIT(OBSPH,M(IAZ),EX,EY,NX,NY,ALFA)
      IF(IMOD.EQ.2) CALL WRIGTT(OBSPH,M(IAZ),EX,EY,NX,NY,ALFA)
C
C CAPTION  - LEGENDE
C -------------------
      IF(NLIGN.GE.1) CALL ECREF(XLEG,YLEG,HX,HY)
      IF(LIMOD.EQ.4) CALL ECREF1(XLEG,YLEG,HX,HY)
C
      CALL CLOSEG
C      CALL DSPLAY(1)
C END DRAW  -FIN DE TRACE
C ------------------------
      WRITE (*,'(A1)') ' '
      READ  (*,'(A1)') REPO
   11 CONTINUE
C -----------------------------------
      IF(NBIMA.NE.0) THEN
      IF(NUIM(IDES).NE.1) GOTO 90
      END IF
C      WRITE (IOUT,9000)
C 9000 FORMAT(1X,'**** TAPEZ RETURN A LA CONSOLE POUR CONTINUER ***'/
C     &       1X,'*************************************************')
C
      IF(ILANG.EQ.1) THEN
       FORM='(1X,''**** TAPEZ RETURN A LA CONSOLE POUR CONTINUER ***''/
     +       1X,''*************************************************'')'
C
      ELSEIF(ILANG.EQ.2) THEN
       FORM='(1X,''**** TYPE RETURN ON KEYBOARD  CONTINUE ***''/
     +       1X,''*******************************************'')'
      ENDIF
      WRITE (IOUT,FORM)
      CALL RPONS(LUTTY,IOUT,0,K)
      IF(K.EQ.1) THEN
      IF(ISAUV.NE.0) CLOSE (ISAUV)
      IF(IIN.NE.LUTTY) CLOSE (IIN)
      RETURN
      END IF
C   90 WRITE (IOUT,9100)
   90 CONTINUE
      IDES=IDES+1
C 9100 FORMAT(1X,' 0  OR RETURN  ==> SAME FUNCTION '/
C     &       1X,' 1             ==> NEW FUNCTION'/
C     &       1X,' 2             ==> RE-INITIALISATION'/
C     &       1X,' OTHER VALUE   ==> STOP')
C
      IF(ILANG.EQ.1) THEN
      FORM='(1X,'' 0  OU RETURN  ==> MEME FONCTION ''/
     +       1X,'' 1             ==> AUTRE FONCTION''/
     +       1X,'' 2             ==> RE-INITIALISATION''/
     +       1X,'' AUTRE VALEUR  ==> ARRET'')'
C
      ELSEIF(ILANG.EQ.2) THEN
      FORM='(1X,'' 0  OR RETURN  ==> SAME FUNCTION ''/
     +       1X,'' 1             ==> NEW FUNCTION''/
     +       1X,'' 2             ==> RE-INITIALIZATION''/
     +       1X,'' OTHER VALUE   ==> STOP'')'
      END IF
      WRITE (IOUT,FORM)
C
      READ (IIN,'(A1)',ERR=90,END=91) REPO
      IF(ISAUV.NE.0) WRITE (ISAUV,'(A1)') REPO
      IF( (REPO.EQ.' ') .OR. (REPO.EQ.'0') ) GOTO 3
      IF(  REPO.EQ.'1'                     ) GOTO 2
      IF(  REPO.EQ.'2'                     ) THEN
C
C   ON FERME LE DEVICE
C
        CALL ENDDEV(ABS(KTRAC))
        GOTO 1
      ENDIF
C   ON FERME LE DEVICE
C
      CALL ENDDEV(ABS(KTRAC))
      RETURN
   91 CONTINUE
      WRITE (IOUT,9200)
      CALL ENDDEV(ABS(KTRAC))
 9200 FORMAT(1X,'END OF FILE !')
 8888 FORMAT(1X,'GIVE NEW VALUE(S)')
      END
