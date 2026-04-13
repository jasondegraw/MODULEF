      real function prsztx(itm,litm,nbln,xmin,xmax,ymin,ymax)
      character*(*) itm
      integer litm,nbln
      real xmin,xmax,ymin,ymax
c     preparation du texte du bouton d'extremas xmin,xmax,ymin,ymax
c     elle calcule la taille du texte
c     en in:
c       itm   = itm du bouton
c      litm   =  nombre de caracteres de 'itm'
c       nbln = nombre de lignes a ajouter a celui que l'on trouvera
c      xmin,xmax,ymin,ymax = extremas du bouton
c     en out:
c       prsztx = taille du texte
c       nbln = nombre de lignes totale
      include 'boutons.ins'
c ======================================================================
      integer i,nl,mxc,nc
      real dx,dy      

      i=0
      nl=1
      mxc=0
      nc=0
1     continue
      i=i+1
      nc=nc+1
      if(i.le.litm)then
        if(itm(i:i).eq.'\\'.and.itm(i+1:i+1).ne.'\\')then
          mxc=max(mxc,nc-1)
          nl=nl+1
          nc=0
        elseif(itm(i:i).eq.'\\'.and.itm(i+1:i+1).eq.'\\')
     +  then
          i=i+1
        endif
        goto 1
      endif
      nl=nbln + nl ! on ajoute l'ancienne valeur de nbln 
      nbln = nl
      if(nl.gt.1)then  ! plusieurs lignes
        mxc=max(mxc,nc)
        dy=(ymax-ymin)/(nl+1)
      else            !une seule ligne
        mxc=litm
        dy=(ymax-ymin)/intrlg
      endif
      if(mxc.ne.0)then
        dx=(xmax-xmin)/mxc
        prsztx=min(dy,dx,sztxmx)
      else
        prsztx=min(dy,sztxmx)
      endif
      end
