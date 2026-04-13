      logical function helpp(ptbut,car,token)
      integer ptbut,token    
      character*1 car
c     fait le help du bouton ptbut 
c    en in:
c      ptbut = pointeur sur bouton sur lequel on a commencer de taper du texte
c      car   = caracter taper
c      token = icode du bouton toucher
c    en out:
c      help = true si on a pu faire un HELP
c     token =0 car on n'a rien clique
      include 'td2d.ins'
      include 'key_board.ins'
      external longg
      integer longg
c ======================================================================
      integer typbt,icod,lcod,litm,rflx
      character*132 cod,itm
      logical onof,desbt,afic
      real valgr
      character*256 buf
      character*256 buf1
      integer nfic2,i,k,status,hlp
      character*12 namhlp(2)
      logical find,find1
      data namhlp/'action.help '
     +           ,'yg.help'/
      
      if(car.ne.help)then
        helpp=.false.
        return
      elseif(ptbut.le.0)then
        call instxt(outfil,
     +    'Pour avoir un HELP'                                          #FR
     +  //': Il faut cliquer un bouton avec la touche HELP!')           #FR
c    +    'To have a HELP'                                              #GB
c    +  //': you must click a button with the key HELP!')               #GB
        helpp=.false.
        call afftxt(outfil)
        return
      endif
       
      helpp=.true.
      find1=.false.
c     pour savoir sur quel bouton il avait commencer de taper du texte 
      call inqbut(ptbut,typbt,cod,lcod,icod,itm,litm,valgr
     +             ,onof,desbt,afic,rflx)  
      do hlp=1,2   ! parcourt des fichiers de help
        call trunit(nfic2)     ! xxxx.help 
        call ouvrir(nfic2,prefix(1:lprefix)//namhlp(hlp)
     +            ,'FORMATTED,OLD',0,status)
        if(status.ne.0)then
          call instxt(outfil,
     +    'HELP:ERREUR a l''ouverture du fichier "'                     #FR
c    +    'HELP:ERROR while opening the file "'                         #GB
     +            //prefix(1:lprefix)//namhlp(hlp)//'"')
          call afftxt(outfil)
          call dring
          return
        endif
        find=.false.
1       continue
        read(nfic2,'(i4,a)',end=999,err=998)i,buf
        if(i.eq.icod)then ! on a trouve le bouton 
          if(find)then
            call instxt(outfil,buf)
            find1=.true.
          elseif(index(buf,'[').eq.0.and.index(buf,'<').eq.0)then
            call instxt(outfil,
     + ' <<<<<<<<<<<<<<<<<<<<<<<<<<  HELP  >>>>>>>>>>>>>>>>>>>>>>>>>>>')
            find=.true.
            k=longg(buf)
            write(buf1,'(a,i4)')'BOUTON   '//buf(1:k)//' =',i
            call instxt(outfil,buf1)
            find1=.true.
          endif
        else
          if(find)then
            find=.false.  ! car possibilite de retrouver le code plus loin
          endif
        endif
        goto 1

998     continue 
c       err
        call instxt(outfil,
     + 'HELP: erreur de lecture dans fichier "'                         #FR
c    + 'HELP: error while reading the file "'                           #GB
     +          //prefix(1:lprefix)//namhlp(hlp)//'"')
        call dring
        print*,' i=',i,' buf="',buf,'"'
        call afftxt(outfil)
999     continue
c       end of file
        close (nfic2)
      enddo
       
      if(.not.find1)then
        call instxt(outfil,'HELP n''a pas trouve????')                  #FR
        call instxt(outfil,'Pour avoir un help il faut cliquer un')     #FR
        call instxt(outfil,' bouton DESIGNABLE avec la touche "help".') #FR
c       call instxt(outfil,'HELP do not find????')                      #GB
c       call instxt(outfil,'To have a HELP you must click a')           #GB
c       call instxt(outfil,' PICKING button whith the key "help".')     #GB
        call dring
      endif
      token=0
      call afftxt(outfil)
      end

