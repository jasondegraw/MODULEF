      SUBROUTINE REFE02(CHOIX,NR,*)
C ======================================================================
C BUT : LES COORDONNEES D'UN POINTE ( INTERACTIF )
C ======================================================================
C ENTREE :
C     CHOIX = 'P' = POINT
C     CHOIX = 'F' = FACETTE
C SORTIE :
C     NR = NOMBRE DE RETURN 1 RESTANT
C     * : RETURN DE REMONTE DE L'ARBRE
C ======================================================================
C PROGRAMMEUR : ARDESHIR GOLGOLAB  INRIA AVRIL 1988
C ======================================================================
C
      COMMON M(1)
      CHARACTER*1 CHOIX
      CHARACTER*20 ITEM,ITEM2,CODE,CODE2,CAR*1,BUFFER*100
C
 1000 FORMAT(/,' >> COORDONNEES : X=',G15.5,'   Y=',G15.5,'   Z=',G15.5,
     +/,' POINT APPARTENANT A LA FACE NUMERO ',I5,' DE REFERENCE ',I3)
 2000 FORMAT('X=',G10.3,' Y=',G10.3,' Z=',G10.3)
 1002 FORMAT(/,' >> COORDONNEES : X=',G15.5,'   Y=',G15.5,'   Z=',G15.5,
     +/,' POINT NUMERO ',I5,' DE REFERENCE ',I3)
 2002 FORMAT('X=',G10.3,'   Y=',G10.3,'   Z=',G10.3,
     +' POINT:',I5,' REF:',I3)
 1004 FORMAT(/,' >> POINT EXTERIEUR')
 1006 FORMAT(' >> FACE: ',I5,' REFERENCE: ',I3)
 1008 FORMAT(' >> PAS DE NOEUD A PROXIMITE')
 1010 FORMAT(/,' >> COORDONNEES : X=',G15.5,'   Y=',G15.5,'   Z=',G15.5,
     +/,' POINT APPARTENANT AU PLAN DE COUPE; SOUS-DOMAINE ELEMENT: ',
     +I3)
 2010 FORMAT('X=',G10.3,' Y=',G10.3,' Z=',G10.3,' SD=',I3)
C
      IMP = IINFO('I')
C
      CALL RACTIV('MENU',1)
      CALL RACTIV('MENU',2)
      CALL RACTIV('GRAF',1)
C
      IF ( CHOIX .EQ. 'P' ) THEN
C
         ITEM = 'NOEUD LE PLUS PROCHE'
         CODE = 'NPP'
C
         CALL ADDARB(1,'REFERENCE POINT...')
         CALL AFFMEN('REFERENCE POINT')
         CALL AFFMEN('MENU QUITTER')
         CALL ALLCOD(1,'NPP')
C
      ELSE IF ( CHOIX .EQ. 'F' ) THEN
         CALL ADDARB(1,'REFERENCE FACETTE')
         CALL AFFMEN('MENU VIDE')
         CALL AFFMEN('MENU QUITTER')
C
         CALL REFECO('> INDIQUEZ UNE FACETTE A L''ECRAN')
    3    CALL GETABS(X,Y,NUFEG,NUFEN,ITEM,CODE,NUITEM,ITEARB,CAR)
         CALL HELP(CAR,'REFEXX',ITEM,*3)
         CALL EFFFEG(2)
C
         IF ( NUFEN .EQ. 1 ) THEN
            IF ( ITEARB .EQ. 1 ) THEN
               GOTO 3
            ELSE
               NR = ITEARB - 2
               CALL SUBARB(1)
               RETURN 1
            ENDIF
C
         ELSE IF ( NUFEN .EQ. 2 ) THEN
               NR = 0
               CALL SUBARB(1)
               RETURN 1
C
         ELSE
C            NUPNT = 0
            CALL REFECO('> JE CHERCHE LA FACETTE')
            CALL COPO3D(X,Y,Z,NUFAC,IREFAC,M)
            IF ( NUFAC .NE. -1 .AND. NUFAC .NE. -3 ) THEN
               WRITE(IMP,1006) NUFAC,IREFAC
               BUFFER = ' '
               WRITE(BUFFER,1006) NUFAC,IREFAC
               CALL REFECO(BUFFER)
C
            ELSE IF ( NUFAC .EQ. - 3 ) THEN
               WRITE(IMP,1010) X,Y,Z , IREFAC
               BUFFER = ' '
               WRITE(BUFFER,2010) X,Y,Z , IREFAC
               CALL REFECO(BUFFER)
            ELSE
               CALL REFECO('> POINT EXTERIEUR')
            ENDIF
            GOTO 3
C
         ENDIF
C
      ELSE
         CALL REFECO('>> REFE02: NON APPELABLE')
         GOTO 1
      ENDIF
C
C ==== POINT :
    1 CALL GETABS(X,Y,NUFEG,NUFEN,ITEM2,CODE2,NUITEM,ITEARB,CAR)
      CALL HELP(CAR,'REFEXX',ITEM,*1)
C
      IF ( NUFEN .LT. 0 ) THEN
         GOTO 1
C
C
      ELSE IF ( NUFEN .EQ. 1 ) THEN
C        === OPTION DU MENU ===
         IF ( ITEARB .EQ. 0 ) THEN
            CALL ALLOFF(1)
            CALL ALLCOD(1,CODE2)
            ITEM = ITEM2
            CODE = CODE2
            GOTO 1
C
         ELSE IF ( ITEARB .EQ. 1 ) THEN
            GOTO 1
C
         ELSE
C           === RETOUR ===
            NR = ITEARB - 2
            CALL SUBARB(1)
            RETURN 1
         ENDIF
C
C
      ELSE IF ( NUFEG .GT. 0 ) THEN
C        === POINTAGE EFFECTUE ===
C
         IF ( CODE .EQ. 'PNT' ) THEN
            NUPNT = 0
            CALL REFECO('> JE CHERCHE LES COORDONNES DU POINTAGE')
            CALL COPO3D(X,Y,Z,NUFAC,IREFAC,M)
            CALL EFFFEG(2)
            IF ( NUFAC .GT. 0 ) THEN
               WRITE(IMP,1000) X,Y,Z,NUFAC,IREFAC
               BUFFER = ' '
               WRITE(BUFFER,2000) X,Y,Z
               CALL REFECO(BUFFER)
            ELSE IF ( NUFAC .EQ. -3 ) THEN
               WRITE(IMP,1010) X,Y,Z,IREFAC
               BUFFER = ' '
               WRITE(BUFFER,2010) X,Y,Z,IREFAC
               CALL REFECO(BUFFER)
            ELSE
               CALL REFECO('> POINT EXTERIEUR')
            ENDIF
C
         ELSE IF ( CODE .EQ. 'NPP' ) THEN
            CALL REFECO('> JE CHERCHE LE NOEUD LE PLUS PROCHE')
            CALL CONO3D(X,Y,Z,NUPNT,NUFAC,IREFPN,M)
            CALL EFFFEG(2)
            IF ( NUFAC .GT. 0   ) THEN
               WRITE(IMP,1002) X,Y,Z,NUPNT,IREFPN
               BUFFER = ' '
               WRITE(BUFFER,2002) X,Y,Z,NUPNT,IREFPN
               CALL REFECO(BUFFER)
            ELSE IF ( NUFAC .NE. -2  ) THEN
               WRITE(IMP,1008)
               CALL REFECO('> PAS DE NOEUD A PROXIMITE')
            ELSE
               CALL REFECO('> POINT EXTERIEUR')
            ENDIF
C
         ELSE
            CALL TILT
         ENDIF
         GOTO 1
C
C
      ELSE IF ( CODE2 .EQ. 'Q' ) THEN
         NR = 0
         CALL SUBARB(1)
         RETURN 1
C
C
      ELSE IF ( NUFEG .EQ. 0 ) THEN
         GOTO 1
C
C
      ELSE
         CALL REFECO('>> REFE02: NON APPELABLE')
         GOTO 1
C
      ENDIF
C
      END
