      SUBROUTINE UCMUOB(CMX,CMY,OBX,OBY,NUMFEN,NUMOBJ,OPTION)
C *******************************************UTILITAIRE GRAPHIQUE*******
C     BUT : ON VEUT LA COORESPONDANCE ENTRE CM CENTIMETRE ET OB UNITE
C            OBJET ENTRE LA FENETRE NUMFEN ET L'OBJET NUMOBJ
C **********************************************************************
C    EN ENTREE :
C                NUMFEN : NUMERO DE LA FENETRE  OU 0
C                NUMOBJ : NUMERO DE L'OBJET  OU 0
C                OPTION : 0 ON CONVERTI DES CENTIMETRES EN UNITE OBJET
C                         SINON ON CONVERTI DES UNITES OBJETS EN CEMTIM.
C    EN SORTIE :
C                OBX,OBY OU CMX,CMY SUIVANT OBJET
C                NUMOBJ : NUMERO DE L'OBJET
C **********************************************************************
C    PROGRAMMEUR : B. MULLER   DECEMBRE 87
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER OPTION
      CALL TRMASQ(XMIM,XMAM,YMIM,YMAM,NUMOBJ)
      CALL TRFENE(XMIF,XMAF,YMIF,YMAF,NUMFEN)
      LARGF = XMAF - XMIF
      LARGM = XMAM - XMIM
      LONGF = YMAF - YMIF
      LONGM = YMAM - YMIM
      IF (OPTION .EQ. 0) THEN
       OBX = CMX * LARGM / LARGF
       OBY = CMY * LONGM / LONGF
      ELSE
       CMX = OBX * LARGF / LARGM
       CMY = OBY * LONGF / LONGM
      ENDIF
      END
