      SUBROUTINE MA23DW(M,XM,ICALL,NFDATA,IBACK,XYZ23,XYZ33)
C ======================================================================
C BUT: CONVERSATIONNEL DU MAILLAGE 3D PAR COUCHE (VERSION 2)
C ---
C IN :
C --  ICALL : 0 APPEL DIRECT
C             1 APPEL VIA APNOP3 ( 'MA23' ) OPTION CREATION
C             2 APPEL VIA APNOP3 ( 'MA23' ) OPTION EXECUTION
C     NFDATA : SI ICALL # 0 , FICHIER DE COMMANDES
C ======================================================================
C A.GOLGOLAB INRIA JUILLET 1988
C ======================================================================
      PARAMETER ( MAXDEF = 1000 , MAXFON = 100 )
      INTEGER M(*)
      REAL    XM(*)
      CHARACTER*72 NOMF2D,NOMF3D,REP,NOMDAT,CAR,KINFO*80
      LOGICAL COLLER,RAPIDE,SAVE,BFONC
      INTEGER DESREF(5,MAXDEF),NUCOU(3,MAXFON)
      REAL MAT(4,4,MAXFON)
      EXTERNAL XYZ23,XYZ33
C
C
      IMPRIM = IINFO('I')
      IF ( ICALL .EQ. 1 ) THEN
         WRITE (IMPRIM,13)
         CALL LIBENT(IMPRE)
         WRITE (IMPRIM,14)
         CALL LIBENT(NIVO1)
         CALL LIBENT(NIVO2)
         IBACK = IBACK + 1
         WRITE (NFDATA,'(3I6,T41,A)') IMPRE,NIVO1,NIVO2,
     +                           '$ IMPRE NIVO2D NIVO3D'
         SAVE = .TRUE.
         GO TO 120
      ELSE IF ( ICALL .EQ. 2 ) THEN
         NUNF2D = 0
         NUNF3D = 0
         CALL LIBENT(IMPRE)
         CALL BAVARD(IMPRE)
         CALL LIBENT(NIVO1)
         CALL LIBENT(NIVO2)
         SAVE = .FALSE.
         GO TO 120
      ELSE
         WRITE (IMPRIM,10)
         NIVO1 = 1
         NIVO2 = 2
      END IF
      CALL BAVARD(0)
C
C      === FICHIER DATA ===
C
 108  WRITE(IMPRIM,200)
      CALL LIBMAJ(CAR)
      CALL CORREC(CAR)
      SAVE = .FALSE.
      IF ( CAR(1:1) .EQ. 'F' .OR. CAR(1:3) .EQ. 'END') STOP
      IF ( CAR(1:1) .EQ. 'C' ) THEN
  105    CONTINUE
         WRITE(IMPRIM,80)
         CALL LIBCAR(NOMDAT)
         SAVE = .TRUE.
         CALL TRUNIT(NFDATA)
         CALL OUVRIS(NFDATA,NOMDAT,' ',0)
         CALL SAVDAT(NFDATA,NOMDAT)
         GOTO 100
      ENDIF
      IF ( CAR(1:1) .NE. 'E' .OR. CAR(1:3) .EQ. 'END') GOTO 108
C === EXECUTION DE MODULE ===
  109 WRITE(IMPRIM,82)
      CALL LIBCAR(NOMDAT)
      CALL TRUNIT(NFDATA)
      CALL OUVRIR(NFDATA,NOMDAT,'OLD',0,IOSTAT)
      IF (IOSTAT.NE.0) THEN
         GOTO 109
      END IF
  110 REWIND NFDATA
      CALL LECTEU (NFDATA)
      IF ( SAVE ) WRITE (IMPRIM,12)
C      === OUVERTURE FICHIER 2D ===
  100 IF (SAVE) WRITE(IMPRIM,13)
      CALL LIBENT(IMPRE)
      CALL BAVARD(IMPRE)
  111 IF (SAVE) WRITE(IMPRIM,20)
      REP = ' '
      CALL LIBCAR(REP)
      NOMF2D = REP
      L = LENSTR(REP)
      CALL CORREC(REP)
      IF ( REP(1:4) .EQ. 'HELP' ) THEN
         CALL HELP('H','MA23XX','NOM FICHIER 2D',*111)
      END IF
      CALL TRUNIT(NUNF2D)
      CALL OUVRIR(NUNF2D,NOMF2D,'OLD,UNFORMATTED',0,IOSTAT)
      IF ( IOSTAT .NE. 0 ) THEN
         GOTO 111
      END IF
      IF (SAVE) WRITE(NFDATA,'(I6,T41,A)') IMPRE,'$ IMPRE '
      IF (SAVE) WRITE(NFDATA,'(A40,T41,A)') NOMF2D(1:L) ,'$ NOMF2D'
C      === OUVERTURE FICHIER 3D
  102 IF (SAVE) WRITE(IMPRIM,30)
      REP = ' '
      CALL LIBCAR(REP)
      NOMF3D = REP
      L = LENSTR(REP)
      CALL CORREC(REP)
      IF ( REP(1:4) .EQ. 'HELP' ) THEN
         CALL HELP('H','MA23XX','NOM FICHIER 3D',*102)
      ENDIF
      CALL TRUNIT(NUNF3D)
      CALL OUVRIR(NUNF3D,NOMF3D,'UNFORMATTED',0,IOSTAT)
      IF ( IOSTAT .NE. 0 ) THEN
         GOTO 102
      ENDIF
      IF (SAVE) WRITE(NFDATA,'(A40,T41,A)') NOMF3D(1:L) ,'$ NOMF3D'
C
  120 CONTINUE
C ====================================================================
C === DEFINITION DE LA FONCTION ======================================
C ====================================================================
      ZINF = 0.
      IBACK = IBACK + 1
      IF (SAVE) WRITE(NFDATA,3000) 
      CALL DEFFOW(M,NBCOU,NFDATA,SAVE,M,IATABZ,ZINF,BFONC,IBACK,
     +            MAXFON,NBFONC,NUCOU,MAT)
C
C =====================================================================
C === OPTIONS =========================================================
C =====================================================================
      IBACK = IBACK + 2
      IF (SAVE) WRITE(NFDATA,3001) 
      IF (SAVE) WRITE(NFDATA,3002) 
      EPS    = 0.001
      COLLER = .FALSE.
      RAPIDE = .TRUE.
      NBDES  = 0
    1 IF (SAVE) WRITE(IMPRIM,70)
      CALL LIBMAJ(REP)
      CALL CORREC(REP)
      IF ( REP(1:4) .EQ. 'HELP' ) THEN
         L = LENSTR(REP)
         IF ( L .EQ. 4 ) THEN
            CALL HELP('H','MA23XX','OPTION',*1)
         ELSE IF ( L .GE. 6 ) THEN
            CALL HELP('H','MA23XX',REP(6:L),*1)
         ELSE
            GOTO 1
         ENDIF
C
      ELSE IF ( REP(1:3) .EQ. 'COL' ) THEN
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,11) ' COLLER '
         COLLER = .TRUE.
         GOTO 1
C
      ELSE IF ( REP(1:3) .EQ. 'IMP' ) THEN
         IF ( SAVE) WRITE(IMPRIM,13)
         CALL LIBENT(IMPRE)
         IMPRE = MIN ( IMPRE,10 )
         IMPRE = MAX ( IMPRE,0  )
         CALL BAVARD(IMPRE)
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,*) ' IMPRE ',IMPRE
         GOTO 1
C
      ELSE IF ( REP(1:3) .EQ. 'EPS' ) THEN
         IF (SAVE) WRITE(IMPRIM,60)
         CALL LIBRSP(EPS)
         EPS = EPS*EPS
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,*) ' EPS ', EPS
         GOTO 1
C
      ELSE IF ( REP(1:3) .EQ. 'BAS' ) THEN
         IF (SAVE) WRITE(IMPRIM,90)
         CALL LIBRSP(ZINF)
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,*) ' BASE ',ZINF
         GOTO 1
C
      ELSE IF ( REP(1:5) .EQ. 'NON_C' ) THEN
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,11) ' NON_COLLER '
         COLLER = .FALSE.
         GOTO 1
C
      ELSE IF ( REP(1:6) .EQ. 'VERVOL' ) THEN
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,11) ' VERVOL '
         RAPIDE = .FALSE.
         GOTO 1
C
      ELSE IF ( REP(1:5) .EQ. 'NON_V' ) THEN
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,11) ' NON_VERVOL '
         RAPIDE = .TRUE.
         GOTO 1
      ELSE IF ( REP(1:3) .EQ. 'REF' ) THEN
         IBACK = IBACK + 2
         IF (SAVE) THEN
            WRITE(NFDATA,3003) 
            WRITE(NFDATA,11) ' REF '
         END IF
         CALL REFCOW(DESREF,NBDES,NBCOU,NFDATA,SAVE,IBACK)
         IBACK = IBACK + 1
         IF (SAVE) WRITE(NFDATA,3005) 
         GOTO 1
C
      ELSE IF ( REP(1:2) .EQ. 'GO' ) THEN
         IF ( ICALL .NE. 1 ) THEN
            IF (SAVE) THEN
               WRITE(NFDATA,3004) 
               WRITE(NFDATA,11) ' GO '
            END IF
         END IF
         IF ( ICALL .EQ. 0 ) THEN
             IF ( CAR(1:1) .EQ. 'C' ) THEN
                CLOSE(NUNF2D)
                CLOSE(NUNF3D)
                CAR(1:1) = 'E'
                SAVE = .FALSE.
                GOTO 110
             END IF
         ENDIF
         IF ( ICALL .EQ. 1 ) THEN
            WRITE (IMPRIM,3006) 
            GO TO 1
         END IF
C
      ELSE IF ( REP(1:3) .EQ. 'FIN' .OR. REP(1:1) .EQ. 'F' 
     +                         .OR. REP(1:3) .EQ. 'END') THEN
         IBACK = IBACK + 2
         IF (SAVE) THEN
            WRITE(NFDATA,3007) 
            WRITE(NFDATA,11) ' GO '
         END IF
         IF ( ICALL .EQ. 0 ) THEN
            CLOSE(NFDATA)
            CLOSE(NUNF2D)
            CLOSE(NUNF3D)
            GOTO 108
          ELSE
            CALL TUER('TABZ',M)
            RETURN
          END IF
C
      ELSE
         IF (SAVE) WRITE(IMPRIM,78)
         GOTO 1
      ENDIF
C
C === APPEL DU MAILLEUR ===
C
      IMPRE = IINFO('BAVARD')
      IF ( ICALL .EQ. 0 ) THEN
         IF ( IMPRE .GT. 1 ) THEN
            WRITE(IMPRIM,1010) NOMF2D,NOMF3D
         ENDIF
      END IF
      IF ( IMPRE .GT. 2 ) THEN
         WRITE(IMPRIM,1020) NBCOU
      ENDIF
      IF ( IMPRE .GT. 3 ) THEN
         IF ( COLLER ) WRITE(IMPRIM,1030)
         IF ( .NOT. RAPIDE ) WRITE(IMPRIM,1040)
      ENDIF
C
      IF ( IATABZ .EQ. - 1 ) THEN
         CALL READRE(2,'TABZ',IATABZ,NBCOU+1,M,NRET)
         XM(IATABZ) = ZINF
      ELSE
         XM(IATABZ) = ZINF
      END IF
C
      CALL MA2D3E(M,XM,NUNF2D,NIVO1,NUNF3D,NIVO2,NBCOU,EPS,
     +            NBFONC,NUCOU,MAT,COLLER,RAPIDE,DESREF,NBDES,
     +            M(IATABZ),BFONC,XYZ23,XYZ33)
C
      CALL BAVARD(0)
C
      IF ( ICALL .NE. 2 ) THEN
         CLOSE(NUNF2D)
         CLOSE(NUNF3D)
      END IF
      IF ( ICALL .EQ. 2 ) RETURN
      GOTO 108  
C
C  10 FORMAT(1X,78('&')/                                                #GB
C    +       ' CALLING THE 3D MESH GENERATOR BY STACKING 2D LAYERS'/    #GB
C    +       1X,78('&'))                                                #GB
C  12 FORMAT(/'   TYPE HELP FOR ASSISTANCE'/)                           #GB
C  11 FORMAT(A)                                                         #GB
C  14 FORMAT(' LEVEL OF THE 2D I.D.S. NOPO                 (I) NIVO2'/  #GB
C    +       ' LEVEL OF THE 3D O.D.S. NOPO                 (I) NIVO3')  #GB
C  13 FORMAT(' PRINT PARAMETER BETWEEN  0 AND 10           (I) IMPRE ') #GB
C  20 FORMAT(' NAME OF FILE CONTAINING THE 2D I.D.S. NOPO  (A) NOMFIC2')#GB
C  30 FORMAT(' NAME OF FILE FOR THE 3D O.D.S. NOPO         (A) NOMFIC3')#GB
C  32 FORMAT('>> RESULTING 3D FILE: ',A)                                #GB
C  60 FORMAT(' DEGENERATION RATIO                          (R) EPS')    #GB
C  70 FORMAT(' >> [OPTIONS] / GO / HELP')                               #GB
C  74 FORMAT(' >> OK')                                                  #GB
C  78 FORMAT(' %% SYNTAX ERROR !')                                      #GB
C  80 FORMAT(' NAME OF COMMAND FILE TO CREATE ?')                       #GB
C  82 FORMAT(' NAME OF COMMAND FILE TO EXCECUTE ?')                     #GB
C  90 FORMAT(' HEIGHT OF THE BOTTOM BASIS                  (R) ZINF')   #GB
C 200 FORMAT(/' -- CREATE THE DATA  =-=  EXECUTE MODULE (DATA ',        #GB
C    +       'EXISTING)  =-=  END  =-=  ?'/4X,'-',21X,'-',36X,'-'/)     #GB
C1010 FORMAT(' 2D I.D.S NOPO     : ',A,/                                #GB
C    +       ' 3D O.D.S. NOPO    : ',A)                                 #GB
C1020 FORMAT(' NUMBER OF LAYERS  : ',I6)                                #GB
C1030 FORMAT(' GLUE TOGETHER THE EXTREMITIES')                          #GB
C1040 FORMAT(' VERIFICATION OF THE VOLUMES')                            #GB
C3000 FORMAT('$ ===  DEFINITION  OF THE FUNCTION  ===')                 #GB
C3001 FORMAT('$ END OF THE FUNCTION DEFINITION')                        #GB
C3002 FORMAT('$ ===========  THE OPTIONS  =========')                   #GB
C3003 FORMAT('$ ===  DESCRIPTION OF THE REFERENCES ===')                #GB
C3004 FORMAT('$ =======  CALLING THE MESH GENERATOR  =======')          #GB
C3005 FORMAT('$ END OF THE REFERENCE DESCRIPTION' )                     #GB
C3006 FORMAT(' %% OPTION IMPOSSIBLE IN THIS MODE ' )                    #GB
C3007 FORMAT('$ =======  CALLING THE MESH GENERATOR  =======')          #GB
C                                                                       
   10 FORMAT(1X,78('&')/                                                #F
     +       ' APPEL DU MAILLEUR 3D PAR EMPILEMENT DE COUCHES 2D'/      #F
     +       1X,78('&'))                                                #F
   12 FORMAT(/'   TAPEZ HELP POUR AIDE'/)                               #F
   11 FORMAT(A)                                                         #F
   14 FORMAT(' NIVEAU DE LA S.D.E. NOPO 2D                 (I) NIVO2'/  #F
     +       ' NIVEAU DE LA S.D.S. NOPO 3D                 (I) NIVO3')  #F
   13 FORMAT(' TAUX D''IMPRESSION ENTRE 0 ET 10             (I) IMPRE ')#F
   20 FORMAT(' NOM DU FICHIER CONTENANT LA S.D.E. NOPO 2D  (A) NOMFIC2')#F
   30 FORMAT(' NOM DU FICHIER POUR LA S.D.S. NOPO 3D       (A) NOMFIC3')#F
   32 FORMAT('>> FICHIER RESULTAT 3D: ',A)                              #F
   60 FORMAT(' RAPPORT DE DEGENERESCENCE                   (R) EPS')    #F
   70 FORMAT(' >> [OPTIONS] / GO / HELP')                               #F
   74 FORMAT(' >> OK')                                                  #F
   78 FORMAT(' %% ERREUR DE SYNTAXE !')                                 #F
   80 FORMAT(' NOM DU FICHIER DE COMMANDES A CREER ?')                  #F
   82 FORMAT(' NOM DU FICHIER DE COMMANDES A EXECUTER ?')               #F
   90 FORMAT(' COTE DE LA BASE INFERIEURE                  (R) ZINF')   #F
  200 FORMAT(/' -- CREATION DU DATA  =-=  EXECUTION MODULE (DATA ',     #F
     +       'EXISTANT)  =-=  FIN  =-=  ?'/4X,'-',22X,'-',38X,'-'/)     #F
 1010 FORMAT(' S.D.E. NOPO 2D    : ',A,/                                #F
     +       ' S.D.S. NOPO 3D    : ',A)                                 #F
 1020 FORMAT(' NOMBRE DE COUCHES : ',I6)                                #F
 1030 FORMAT(' RECOLLEMENT DES EXTREMITES')                             #F
 1040 FORMAT(' VERIFICATION DES VOLUMES')                               #F
 3000 FORMAT('$ ===  DEFINITION DE LA FONCTION  ===')                   #F
 3001 FORMAT('$ FIN DE LA DEFINITION DE LA FONCTION')                   #F
 3002 FORMAT('$ ===========  LES OPTIONS  =========')                   #F
 3003 FORMAT('$ ===  DESCRIPTION DES REFERENCES ===')                   #F
 3004 FORMAT('$ =======  APPEL DU MAILLEUR  =======')                   #F
 3005 FORMAT('$ FIN DE DESCRIPTION DES REFERENCES' )                    #F
 3006 FORMAT(' %% OPTION IMPOSSIBLE DANS CE MODE ' )                    #F
 3007 FORMAT('$ =======  APPEL DU MAILLEUR  =======')                   #F
C
      END

