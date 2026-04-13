      SUBROUTINE CNVA3P(M,XM,NFDATA,DETAIL,NPOINT,ICONT,IBACK)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DE APNOP3
C  ---    MOT CLE 'POINTS'
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR :  P-L GEORGE     INRIA 85
C  ....................................................................
      CHARACTER*4 OUINON
      CHARACTER*68 TEXTE
      LOGICAL ITEST,ISORT,DETAIL,ICONT
      DIMENSION M(*),XM(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
C
      IF ( NFDATA .LT. 0 ) THEN
         NFDATA = - NFDATA
         ICOL = 1
      ELSE
         ICOL = 0
      END IF
C
C    MOT CLEF 'POIN'
C    --------------
      IF ( ICOL .EQ. 0 ) THEN
         IF ( DETAIL ) WRITE (IMPRIM,1000)
    1    WRITE (IMPRIM,1005)
         CALL LIBENT(IMPRE)
         CALL LIBENT(NPOINT)
         IF ( NPOINT .LT. 0 ) THEN
           IBACK = 0
           WRITE (NFDATA,'(2I6,T41,A)') IMPRE,NPOINT,'$ IMPRE NPOINT  $'
           NPOINT = - NPOINT
           WRITE (IMPRIM,'(A9,I6,A)') ' **  LES ',NPOINT,
     +           ' POINTS SERONT DONNES VIA SPDPTS(*) '
           RETURN
         END IF
C
         IF ( NPOINT .EQ. 0 ) THEN
            CALL REPONT(ILANG,ITEST,' %%  NPOINT = 0               ')
            IF ( ITEST ) RETURN
            GO TO 1
         END IF
      END IF
C     --- ADRESSER 2 TABLEAUX  ---
      LONGRE = NPOINT
      LONGXY = 3 * NPOINT
      IAREF  = 0
      IACOOR = 0
      CALL READRE(1,'CNP1',IAREF,LONGRE,M,IRET)
      CALL READRE(2,'CNP2',IACOOR,LONGXY,M,IRET)
C
      IF ( ICOL .EQ. 0 ) THEN
         IBACK = IBACK + 1
         WRITE(NFDATA,2000) IMPRE,NPOINT
      END IF
      IF ( DETAIL ) WRITE (IMPRIM,1010)
      WRITE(NFDATA,2010)
      IBACK = IBACK + 1
      IAR = IAREF
      IAXY = IACOOR
      DO 3 J1 = 1,NPOINT
         WRITE (IMPRIM,1015) J1
         CALL LIBENT(NOREF)
         IF ( NOREF .LT. 0 ) THEN
            ICONT = .FALSE.
            RETURN
         END IF
         CALL LIBRSP(XX)
         CALL LIBRSP(YY)
         CALL LIBRSP(ZZ)
         IBACK = IBACK + 1
         M(IAR)     = NOREF
         XM(IAXY)   = XX
         XM(IAXY+1) = YY
         XM(IAXY+2) = ZZ
         IAR  = IAR  + 1
         IAXY = IAXY + 3
    3 CONTINUE
C     ---  CONTROLE   ---
    4  IF (ILANG .EQ. 1) THEN
         CALL REPONT(ILANG,ITEST,' -- REMAIN IN THIS KEYWORD    ')
       ELSE
         CALL REPONT(ILANG,ITEST,' -- RESTER DANS CE MOT-CLE    ')
       END IF
       IF ( .NOT. ITEST ) GO TO 7
       WRITE (IMPRIM,3010)
       CALL LIBMAJ(TEXTE)
       IF ( TEXTE(1:1) .EQ. 'A' ) THEN
C        ---  ANNULER   ---
          CALL TUER('CNP1',M)
          CALL TUER('CNP2',M)
          RETURN
       ELSE IF ( TEXTE(1:1) .EQ. 'M' ) THEN
C        ---  MODIFIER   ---
          WRITE (IMPRIM,3020)
          CALL LIBENT(NUM)
          J2 = IAREF + NUM - 1
          J1 = IACOOR + 3 * ( NUM - 1 )
          WRITE (IMPRIM,1015) NUM
          CALL LIBENT(M(J2))
          CALL LIBRSP(XM(J1))
          CALL LIBRSP(XM(J1+1))
          CALL LIBRSP(XM(J1+2))
          GO TO 4
       ELSE IF ( TEXTE(1:1) .EQ. 'I' ) THEN
C        ---  IMPRIMER   ---
         J2 = IAREF
         J1 = IACOOR
         IMIN = 1
         IMAX = NPOINT
         IF ( NPOINT .GT. 15 ) THEN
            WRITE (IMPRIM,3030)
            CALL LIBENT(IMIN)
            CALL LIBENT(IMAX)
            IMIN = MAX(1,IMIN)
            IMIN = MIN(IMIN,NPOINT)
            IMAX = MIN(IMAX,NPOINT)
            IMAX = MAX(IMAX,1)
         END IF
         DO 6 J=IMIN,IMAX
            WRITE(IMPRIM,2015) J,M(J2),XM(J1),XM(J1+1),XM(J1+2)
            J2 = J2 + 1
            J1 = J1 + 3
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
         WRITE(NFDATA,2015) J,M(J2),XM(J1),XM(J1+1),XM(J1+2)
         J2 = J2 + 1
         J1 = J1 + 3
    8 CONTINUE
C
      CALL TUER('CNP1',M)
      CALL TUER('CNP2',M)
C
C1000 FORMAT(' PRINT PARAMETER                           (I) IMPRE'     #GB
C    + /     ' NUMBER OF CHARACTERISTIC POINTS IN DOMAIN (I) NPOINT')   #GB
C1005 FORMAT(' --  IMPRE NPOINT ?')                                     #GB
C2000 FORMAT(2I6,T41,'$ IMPRE NPOINT  $')                               #GB
C1010 FORMAT(' FOR EACH POINT OF NUMBER ''NOP'' : '/                    #GB
C    +       '                     ITS REFERENCE (I)   NOREF'/          #GB
C    +       '                     ITS ABSCISSA  (R)   X'/              #GB
C    +       '                     ITS ORDINATE  (R)   Y'/              #GB
C    +       '                     ITS SIDE      (R)   Z'/              #GB
C    + ' ** IF NOREF < 0 , SKIP THE CONTROLS AND EXIT',                 #GB
C    + ' FROM ''POINTS''')                                              #GB
C1015 FORMAT(' --  POINT NUMBER ',I6,' : NOREF X Y Z ? ')               #GB
C2010 FORMAT('$   NOP   NOREF   X   Y   Z ')                            #GB
C2015 FORMAT(I6,2X,I6,9X,E12.6E2,5X,E12.6E2,5X,E12.6E2)                 #GB
C3010 FORMAT(' --  DELETE - MODIFY - PRINT ?')                          #GB
C3020 FORMAT(' --  NUMBER OF THE POINT TO MODIFY ?')                    #GB
C3030 FORMAT(' --  FIRST AND LAST POINT TO PRINT ?')                    #GB
C
 1000 FORMAT(' PARAMETRE D'' IMPRESSION                      (I) IMPRE' #F
     + /     ' NOMBRE DE POINTS CARACTERISTIQUES DU DOMAINE (I) NPOINT')#F
 1005 FORMAT(' --  IMPRE NPOINT ?')                                     #F
 2000 FORMAT(2I6,T41,'$ IMPRE NPOINT  $')                               #F
 1010 FORMAT(' POUR CHAQUE POINT DE NUMERO  ''NOP'' : '/                #F
     +       '                      SA REFERENCE (I)   NOREF'/          #F
     +       '                      SON ABSCISSE (R)   X'/              #F
     +       '                      SON ORDONNEE (R)   Y'/              #F
     +       '                      SA COTE      (R)   Z'/              #F
     + ' ** SI NOREF < 0 , ON SUPPRIME LES CONTROLES ET ON SORT',       #F
     + ' DE ''POINTS''')                                                #F
 1015 FORMAT(' --  POINT NUMERO ',I6,' : NOREF X Y Z ? ')               #F
 2010 FORMAT('$   NOP   NOREF   X   Y   Z ')                            #F
 2015 FORMAT(I6,2X,I6,9X,E12.6E2,5X,E12.6E2,5X,E12.6E2)                 #F
 3010 FORMAT(' --  ANNULER - MODIFIER - IMPRIMER ?')                    #F
 3020 FORMAT(' --  NUMERO DU POINT A MODIFIER ?')                       #F
 3030 FORMAT(' --  PREMIER ET DERNIER POINTS A IMPRIMER ?')             #F
C
      END
