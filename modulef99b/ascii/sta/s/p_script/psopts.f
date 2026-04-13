      subroutine psopts(icode,buf,xmax,ymax,horiz,kadre,logo,dlf,imp
     +,grist,grisf,color,paper,xpapier,ypapier,fname,sizef,maxcolo
     +,format,printer_name)
      character*(*) buf
      real xmax,ymax,xpapier,ypapier
      logical horiz,kadre,logo,dlf,imp,grist,grisf,color,paper
      character*(*) fname
      integer sizef,icode,maxcolo
      character*3 format
      character*16 printer_name
c     si icode =0 on imprime les options (HELP)
c     si icode #0 on decode le texte et on rempli les parametres
 
      integer deb,fin,i,j,k,sizep
      real yymax,xxmax,marg

      double precision decod
      integer nextb
      external decod,nextb
 
      if(icode.eq.0)then
c        IMPRESSION DU HELP
      print*,'        INTERPRETATION DES OPTIONS POUR POSTSCRIPT'       #FR
      print*,'                   Version du 17/6/1998'                  #FR
      print*,'            le separateur de champs est le blanc'         #FR
      print*,'            les options par defaut sont indiquees par ->' #FR
      print*,'            les options peuvent etre en minuscules'       #FR
     +                                       ,' ou en MAJUSCULES'       #FR
c     print*,'        OPTIONS INTERPRETATION FOR POSTSCRIPT'            #GB
c     print*,'            the field separator is the blank character'   #GB
c     print*,'            default options are indicated by ->'          #GB
c     print*,'            options are not case sensitive'               #GB
      print*,' '
      print*,'-> a4     format a4  ( 21   x 29.7 cm.)'
      print*,'   a3     format a3  ( 29.7 x 42   cm.)'
      print*,'   b4     format b4  ( 21.5 x 27.9 cm.)'
      print*,'   b3     format b3  ( 27.9 x 43.1 cm.)'
      print*,'   wb3    format wb3 ( 32   x 46.5 cm.)'
      print*,' '
      print*,'   xFLOAT FLOAT=longueur en centimetres sur l''axe des X' #FR
      print*,'   yFLOAT FLOAT=longueur en centimetres sur l''axe des Y' #FR
      print*,'      Ces valeurs sont bornees par le format A4 ou A3 ou' #FR
     +      ,' ... precedement defini.'                                 #FR
c     print*,'   xFLOAT FLOAT=length in centimeters on the X axe'       #GB
c     print*,'   yFLOAT FLOAT=length in centometers on the Y axe'       #GB
c     print*,'      these values are limited by the A4 or A3 format '   #GB
c    +      ,' ... defined before.'                                     #GB
      print*,' '
      print*,'-> logo    imprime le logo ( nom utilisateur, date, ... )'#FR
      print*,'                      en bas de la feuille'               #FR
      print*,'   nlogo   pas d''impression du logo'                     #FR
c     print*,'-> logo    print the logo ( user name, date, ... )'       #GB
c     print*,'                      at the buttom of the page'          #GB
c     print*,'   nlogo   no impression of the logo'                     #GB
      print*,' '
      print*,'   gray    tout est en gris (',maxcolo,' couleurs)'       #FR
c     print*,'   gray    all is draw in grey (',maxcolo,' colors)'      #GB
      print*,'   bw      tout est en noir/blanc (2 couleurs!)'          #FR
c     print*,'   bw      all is draw in black/white (2 colors!)'        #GB
      print*,'-> gray&bw facettes en gris texte et lignes en noir/blanc'#FR
     +                           ,' (',maxcolo,' couleurs)'             #FR
c     print*,'-> gray&bw faces in grey, texte and lines in black/white' #GB
c    +                           ,' (',maxcolo,' colors)'               #GB
      print*,'   color   pour postscript couleur (',maxcolo,' couleurs)'#FR
      print*,'            Sortie de l''image sur l''imprimante'         #FR
      print*,'            postscript couleur du batiment 16'            #FR
c     print*,'   color   for color postscript  (',maxcolo,' colors)'    #GB
c     print*,'            output of the picture on the color line'      #GB
c     print*,'            printer postscript   '                        #GB
      print*,' '
      print*,'-> delete   delete le fichier temporair cree'             #FR
      print*,'   ndelete  ne delete pas le fichier temporair cree'      #FR
c     print*,'-> delete   delete the created temporary file'            #GB
c     print*,'   ndelete  do not delele the created temporary file'     #GB
      print*,' '
      print*,'-> cadre   trace le cadre'                                #FR
      print*,'   ncadre  ne trace pas le cadre'                         #FR
c     print*,'-> cadre   draw a contour'                                #GB
c     print*,'   ncadre  do not draw a contour'                         #GB
      print*,' '
      print*,'-> h       feuille horizontale'                           #FR
      print*,'   v       feuille verticale'                             #FR
c     print*,'-> h       horizontal paper'                              #GB
c     print*,'   v       vertical paper'                                #GB
      print*,'        '
      print*,'-> paper   sortie sur papier'                             #FR
      print*,'   slide   sortie sur transparent ( si possible)'         #FR
c     print*,'-> paper   output of the picture on paper'                #GB
c     print*,'   slide   output of the picture on a slide'              #GB
      print*,'        '
      print*,'-> p       impression  puis destruction du fichier'       #FR
      print*,'   np      pas d''impression du fichier'                  #FR
c     print*,'-> p       printing then deleting of the file'            #GB
c     print*,'   np      no printing of the file'                       #GB
      print*,' '
      print*,'   printer:PRINTER PRINTER imprimante de sortie'          #FR
      print*,'->         PRINTER=$(PRINTER) si noir et blanc'           #FR
      print*,'->         PRINTER=Imprimante couleur si color'           #FR
c      print*,'   printer:PRINTER PRINTER output printer name'          #GB
c      print*,'->         PRINTER=$(PRINTER) if black&white'            #GB
c      print*,'->         PRINTER=Color printer if color'               #GB
      print*,' '
      print*,'   fFILENAME FILENAME nom du fichier de sortie'           #FR
      print*,'             on creera le fichier FILENAME.ps '           #FR
      print*,'                               ou FILENAME.ps0001 ...'    #FR
      print*,'             implique pas de destruction du fichier'      #FR
c     print*,'   fFILENAME FILENAME is the name of the output file'     #GB
c     print*,'             we shall create the file FILENAME.ps '       #GB
c     print*,'                               or FILENAME.ps0001 ...'    #GB
c     print*,'             this implies no deleting of the file'        #GB
      print*,'  '
      print*,'  Exemple:'
      print*,'     A4  X6.2  Y12.4  GRAY V Fimage'
      print*,'  Le dessin sera dans une rectangle de 6.2x12.4 cm. '     #FR
      print*,' dans une feuille verticale de format A4,'                #FR
     +        ,' et il sera sauve dans le fichier "image"'              #FR
c     print*,'  The drawing wil be in a  6.2x12.4 cm. square '          #GB
c     print*,' on a vertical sheet of paper of A4 size,'                #GB
c    +        ,' and it will be save in the file "image"'               #GB
        return
      endif
 
      xpapier=21.
      ypapier=29.7
      marg=2.
      format='a4'
      xxmax=1.e+30
      yymax=1.e+30
      logo=.true.
      horiz=.true.
      kadre=.true.
      dlf=.true.
      imp=.true.
      grisf=.true.
      grist=.false.
      color=.false.
      sizef=0
      sizep=0
      paper=.true.
      fname='/tmp/laser'
      printer_name=' '
 
      do fin=len(buf),1,-1
        if(buf(fin:fin) .ne. ' ') goto 9
      enddo
      fin=0
 9    continue 
      fin=len(buf)
      deb=1
      j=1
1     continue
      if(deb.le.fin)then
        if(buf(deb:deb).eq.' ')then
          deb=deb+1
          goto 1
        endif
        j=deb+nextb(buf(deb:fin))-1
        if(buf(deb:deb).eq.'f'.or.buf(deb:deb).eq.'F')then
          fname=' '
          do i=deb+1,j-1
            sizef=sizef+1
            fname(sizef:sizef)=buf(i:i)
          enddo
          dlf=sizef.eq.0
        elseif(buf(deb:deb+7).eq.'printer:'
     +  .or.buf(deb:deb+7).eq.'PRINTER:')then
          printer_name=' '
          sizep=0
          do  i=deb+8,j-1
            sizep=sizep+1
            printer_name(sizep:sizep)=buf(i:i)
          enddo
        elseif(buf(deb:deb).eq.'x'.or.buf(deb:deb).eq.'X')then
          xxmax=decod(buf(deb+1:j-1),k)
        elseif(buf(deb:deb).eq.'y'.or.buf(deb:deb).eq.'Y')then
          yymax=decod(buf(deb+1:j-1),k)
        elseif(buf(deb:j-1).eq.'a4'.or.buf(deb:j-1).eq.'A4')then
          format='a4'
        elseif(buf(deb:j-1).eq.'a3'.or.buf(deb:j-1).eq.'A3')then
          format='a3'
        elseif(buf(deb:j-1).eq.'b4'.or.buf(deb:j-1).eq.'B4')then
          format='b4'
        elseif(buf(deb:j-1).eq.'b3'.or.buf(deb:j-1).eq.'B3')then
          format='b3'
        elseif(buf(deb:j-1).eq.'wb3'.or.buf(deb:j-1).eq.'WB3')then
          format='wb3'
        elseif(buf(deb:j-1).eq.'logo'.or.buf(deb:j-1).eq.'LOGO')then
          logo=.true.
        elseif(buf(deb:j-1).eq.'nlogo'.or.buf(deb:j-1).eq.'NLOGO')then
          logo=.false.
        elseif(buf(deb:j-1).eq.'gray'.or.buf(deb:j-1).eq.'GRAY')then
          grisf=.true.
          grist=.true.
        elseif(buf(deb:j-1).eq.'bw'.or.buf(deb:j-1).eq.'BW')then
          grisf=.false.
          grist=.false.
        elseif(buf(deb:j-1).eq.'gray&bw'.or.buf(deb:j-1).eq.'GRAY&BW')
     +  then
          grisf=.true.
          grist=.false.
        elseif(buf(deb:j-1).eq.'color'.or.buf(deb:j-1).eq.'COLOR')then
          color=.true.
        elseif(buf(deb:j-1).eq.'cadre'.or.buf(deb:j-1).eq.'CADRE')then
          kadre=.true.
        elseif(buf(deb:j-1).eq.'ncadre'.or.buf(deb:j-1).eq.'NCADRE')then
          kadre=.false.
        elseif(buf(deb:j-1).eq.'paper'.or.buf(deb:j-1).eq.'PAPER')then
          paper=.true.
        elseif(buf(deb:j-1).eq.'slide'.or.buf(deb:j-1).eq.'SLIDE')then
          paper=.false.
        elseif(buf(deb:j-1).eq.'delete'.or.buf(deb:j-1).eq.'DELETE')then
          dlf=.true.
        elseif(buf(deb:j-1).eq.'ndelete'.or.buf(deb:j-1).eq.'NDELETE')
     +  then
          dlf=.false.
        elseif(buf(deb:j-1).eq.'h'.or.buf(deb:j-1).eq.'H')then
          horiz=.true.
        elseif(buf(deb:j-1).eq.'v'.or.buf(deb:j-1).eq.'V')then
          horiz=.false.
        elseif(buf(deb:j-1).eq.'p'.or.buf(deb:j-1).eq.'P')then
          imp=.true.
        elseif(buf(deb:j-1).eq.'np'.or.buf(deb:j-1).eq.'NP')then
          imp=.false.
        else
          print*,'"',buf(deb:j-1),'"'
     +      ,'    option inconnue on la saute'                          #FR
c    +      ,'    unknown option we skip it'                            #GB
        endif
        deb=j
        goto 1
      endif
      if(format.eq.'a4')then
        xpapier=21.
        ypapier=29.7
!        if(color)then
!          xxmax=min(xxmax,19.9)
!          yymax=min(yymax,27.3)
!          marg=3.6
!        else
          xxmax=min(xxmax,xpapier -2.)
          yymax=min(yymax,ypapier -2.)
!        endif
      elseif(format.eq.'a3')then
        xpapier=29.7
        ypapier=42.
!        if(color)then
!          xxmax=min(xxmax,28.6)
!          yymax=min(yymax,39.6)
!          marg=3.6
!        else
          xxmax=min(xxmax,xpapier -2.)
          yymax=min(yymax,ypapier -2.)
!        endif
      elseif(format.eq.'b4')then
        xpapier=21.5
        ypapier=27.9
!        if(color)then
!          xxmax=min(xxmax,xpapier -2.)
!          yymax=min(yymax,ypapier -2.)
!        else
          xxmax=min(xxmax,xpapier -2.)
          yymax=min(yymax,ypapier -2.)
!        endif
      elseif(format.eq.'b3')then
        xpapier=27.9
        ypapier=43.1
!        if(color)then
!          xxmax=min(xxmax,xpapier -2.)
!          yymax=min(yymax,ypapier -2.)
!        else
          xxmax=min(xxmax,xpapier -2.)
          yymax=min(yymax,ypapier -2.)
!        endif
      elseif(format.eq.'wb3')then
        xpapier=32.
        ypapier=46.5
!        if(color)then
!          xxmax=min(xxmax,29.5)
!          yymax=min(yymax,43.6)
!          marg=3.6
!        else
          xxmax=min(xxmax,xpapier -2.)
          yymax=min(yymax,ypapier -2.)
!        endif
      endif
C    --
      if(color)then
        grisf=.true.
        grist=.true.
      endif
c     pour le centrage:
      ymax=min(xxmax,xpapier-marg)
      xmax=min(yymax,ypapier-marg)
      if(xmax.lt.1..or.ymax.lt.1.) then
        print*,'DESSIN TROP PETIT ON PREND LE FORMAT MAXI'              #FR
c       print*,'DRAWING LIMITS TOO SMALL, WE TAKE THE LARGEST SIZE'     #GB
        xmax = ypapier -marg
        ymax = xpapier -marg
      endif
      if(.not.horiz)then   ! swap xmax ymax
        xxmax=xmax
        xmax=ymax
        ymax=xxmax
      endif
      print*,'resultat de l''interpretation des parametres de'          #FR
c     print*,'results of the parameters interpretation of'              #GB
      print*,'  "',buf(1:fin),'"'
      print*,'- format= ',format
      print*,'- xpapier=',xpapier,' cm.'
      print*,'- ypapier=',ypapier,' cm.'
      print*,'- xmax=',xmax,' cm.'
      print*,'- ymax=',ymax,' cm.'
      print*,'- marge=',marg,' cm.'
      print*,'- horiz=',horiz
      print*,'- cadre=',kadre
      print*,'- logo=',logo
      print*,'- delete=',dlf
      print*,'- impression=',imp
      print*,'- gris-traits=',grist
      print*,'- gris-faces=',grisf
      print*,'- color=',color
      print*,'- paper=',paper
      print*,'- size-filename=',sizef
      if(sizef.gt.0)print*,'- FILENAME="',fname(1:sizef),'"'
      if(sizep.gt.0)print*,'- PRINTER="',printer_name(1:sizep),'"'
      end
