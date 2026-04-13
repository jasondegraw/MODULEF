      SUBROUTINE CNVAPP(M,XM,NFDATA,DETAIL,NPOINT,ICONT,IBACK)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DE APNOPO
C  ---    MOT CLE 'POINTS'
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR :  P-L GEORGE     INRIA 85
C  ....................................................................
      CHARACTER*68 TEXTE
      LOGICAL ITEST,DETAIL,ICONT
      DIMENSION M(*),XM(*)
C
      ILANG  = IINFO('LANGUE')
      IMPRIM = IINFO('I')
C
C    MOT CLEF 'POIN'
C    --------------
      IF ( DETAIL ) WRITE (IMPRIM,1000)
    1 WRITE (IMPRIM,1020)
      CALL LIBENT(IMPRE)
      CALL LIBENT(NPOINT)
      IF ( NPOINT .LT. 0 ) THEN
        IBACK = 0
        WRITE (NFDATA,1030) IMPRE,NPOINT
        NPOINT = - NPOINT
        WRITE (IMPRIM,1040) NPOINT
        RETURN
      END IF
C
      IF ( NPOINT .EQ. 0 ) THEN
         CALL REPONT(ILANG,ITEST,' %%  NPOINT = 0               ')
         IF ( ITEST ) RETURN
         GO TO 1
      END IF
C     --- ADRESSER 2 TABLEAUX  ---
      LONGRE = NPOINT
      LONGXY = 2 * NPOINT
      IAREF  = 0
      IACOOR = 0
      CALL READRE(1,'CNP1',IAREF,LONGRE,M,IRET)
      CALL READRE(2,'CNP2',IACOOR,LONGXY,M,IRET)
C
      IBACK = IBACK + 1
      WRITE (NFDATA,1050)  IMPRE,NPOINT
      IF ( DETAIL ) WRITE (IMPRIM,1010)
      WRITE (NFDATA,1060)
      IBACK = IBACK + 1
      IAR = IAREF
      IAXY = IACOOR
      DO 3 J1 = 1,NPOINT
         WRITE (IMPRIM,1070) J1
         CALL LIBENT(NOREF)
C         IF ( NOREF .LT. 0 ) THEN
C            ICONT = .FALSE.
C            RETURN
C         END IF
         CALL LIBRSP(XX)
         CALL LIBRSP(YY)
         IBACK = IBACK + 1
         M(IAR)     = NOREF
         XM(IAXY)   = XX
         XM(IAXY+1) = YY
         IAR  = IAR  + 1
         IAXY = IAXY + 2
    3 CONTINUE
C     ---  CONTROLE   ---
    4 IF (ILANG .EQ. 1) THEN
       CALL REPONT(ILANG,ITEST,' -- REMAIN IN THIS KEYWORD    ')
      ELSE
       CALL REPONT(ILANG,ITEST,' -- RESTER DANS CE MOT-CLE    ')
      END IF
       IF ( .NOT. ITEST ) GO TO 7
       WRITE (IMPRIM,1080)
       CALL LIBMAJ(TEXTE)
       IF ( TEXTE(1:1) .EQ. 'A' ) THEN
C        ---  ANNULER   ---
          CALL TUER('CNP1',M)
          CALL TUER('CNP2',M)
          RETURN
       ELSE IF ( TEXTE(1:1) .EQ. 'M' ) THEN
C        ---  MODIFIER   ---
          WRITE (IMPRIM,1090)
          CALL LIBENT(NUM)
          IF ( NUM .GT. NPOINT ) THEN
             WRITE (IMPRIM,2000)
             GO TO 4
          END IF
          J2 = IAREF + NUM - 1
          J1 = IACOOR + 2 * ( NUM - 1 )
          WRITE (IMPRIM,1070) NUM
          CALL LIBENT(M(J2))
          CALL LIBRSP(XM(J1))
          CALL LIBRSP(XM(J1+1))
          GO TO 4
       ELSE IF ( TEXTE(1:1) .EQ. 'I' ) THEN
C        ---  IMPRIMER   ---
         J2 = IAREF
         J1 = IACOOR
         IMIN = 1
         IMAX = NPOINT
         IF ( NPOINT .GT. 15 ) THEN
         WRITE (IMPRIM,2010)
            CALL LIBENT(IMIN)
            CALL LIBENT(IMAX)
            IMIN = MAX(1,IMIN)
            IMIN = MIN(IMIN,NPOINT)
            IMAX = MIN(IMAX,NPOINT)
            IMAX = MAX(IMAX,1)
            J2 = J2 + IMIN - 1
            J1 = J1 + 2 * ( IMIN - 1 )
         END IF
         DO 6 J=IMIN,IMAX
            WRITE(IMPRIM,2020) J,M(J2),XM(J1),XM(J1+1)
            J2 = J2 + 1
            J1 = J1 + 2
    6    CONTINUE
         GO TO 4
C        ---  ERREUR   ---
       ELSE
          GO TO 4
       END IF
C     ---  REPORT   ---
    7 CONTINUE
      J2 = IAREF
      J1 = IACOOR
      IBACK = 0
      DO 8 J=1,NPOINT
         WRITE (NFDATA,2020) J,M(J2),XM(J1),XM(J1+1)
         J2 = J2 + 1
         J1 = J1 + 2
    8 CONTINUE
C
      CALL TUER('CNP1',M)
      CALL TUER('CNP2',M)
C
C1000 FORMAT(' PRINT PARAMETER                             (I) IMPRE'   #GB
C    + /     ' NUMBER OF CHARACTERISTIC POINTS             (I) NPOINT'/ #GB
C    +' ** NPOINT < 0 : THE NPOINT POINTS ARE ENTERED VIA SPDPTS() '/)  #GB
C1010 FORMAT(' FOR EACH POINT :  ITS REFERENCE            (I)   NOREF'/ #GB
C    +       '                   ITS ABSCISSA             (R)   X'/     #GB
C    +       '                   ITS ORDONATE             (R)   Y'/     #GB
C    + ' ** FOR NOREF < 0 , SUPPRESS CONTROLES AND EXIT',               #GB
C    + ' FROM ''POINTS''')                                              #GB
C1020 FORMAT(' --  IMPRE NPOINT ?' )                                    #GB
C1030 FORMAT(2I6,T41,'$ IMPRE NPOINT  $'  )                             #GB
C1040 FORMAT(' **  THE ',I6,' POINTS ARE FURNISHED VIA SPDPTS(*) ' )    #GB
C1050 FORMAT(2I6,T41,'$ IMPRE NPOINT  $' )                              #GB
C1060 FORMAT('$   NOP   NOREF(NOP)     X(NOP).            Y(NOP).  $')  #GB
C1070 FORMAT(' --  POINT NUMBER ',I6,' : NOREF X Y ? ')                 #GB
C1080 FORMAT(' --  DELETE - MODIFY - PRINT ?' )                         #GB
C1090 FORMAT(' --  NUMBER OF THE POINT TO MODIFY ?' )                   #GB
C2000 FORMAT(' %%  ERROR CNVAPP : NUM > NPOINT' )                       #GB
C2010 FORMAT(' --  FIRST AND LAST POINTS TO PRINT ?' )                  #GB
C2020 FORMAT(I6,2X,I6,9X,E12.6E2,5X,E12.6E2)                            #GB
C                                                                       #GB
C
 1000 FORMAT(' PARAMETRE D''IMPRESSION                      (I) IMPRE'  #F
     + /     ' NOMBRE DE POINTS CARACTERISTIQUES           (I) NPOINT'/ #F
     +' ** NPOINT < 0 : LES -NPOINT POINTS SONT FOURNIS VIA SPDPTS() '/)#F
 1010 FORMAT(' POUR CHAQUE POINT :  SA REFERENCE           (I)   NOREF'/#F
     +       '                      SON ABSCISSE           (R)   X'/    #F
     +       '                      SON ORDONNEE           (R)   Y'/    #F
     + ' ** POUR NOREF < 0 , SUPPRESSION DES CONTROLES ET SORTIE',      #F
     + ' DE ''POINTS''')                                                #F
 1020 FORMAT(' --  IMPRE NPOINT ?' )                                    #F
 1030 FORMAT(2I6,T41,'$ IMPRE NPOINT  $'  )                             #F
 1040 FORMAT(' **  LES ',I6,' POINTS SERONT DONNES VIA SPDPTS(*) ' )    #F
 1050 FORMAT(2I6,T41,'$ IMPRE NPOINT  $' )                              #F
 1060 FORMAT('$   NOP   NOREF(NOP)     X(NOP).            Y(NOP).  $')  #F
 1070 FORMAT(' --  POINT NUMERO ',I6,' : NOREF X Y ? ')                 #F
 1080 FORMAT(' --  ANNULER - MODIFIER - IMPRIMER ?' )                   #F
 1090 FORMAT(' --  NUMERO DU POINT A MODIFIER ?' )                      #F
 2000 FORMAT(' %%  ERREUR CNVAPP : NUM > NPOINT' )                      #F
 2010 FORMAT(' --  PREMIER ET DERNIER POINTS A IMPRIMER ?' )            #F
 2020 FORMAT(I6,2X,I6,9X,E12.6E2,5X,E12.6E2)                            #F
                                                                        #F
C
      END
