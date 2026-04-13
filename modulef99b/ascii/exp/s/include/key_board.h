/*c=======================================================================*/
/*c     defini pour un device particulier la valeur de certaines touches  */
/*c         c'est la valeur rendue par getxyc                             */

struct keyboard_CC{
      char bs,cr,
      del,mark,line_del,char_del,marg_left,cmd,shell,marg_right,
      pad_left,curs_down,pad_right,curs_left,next_window,
      curs_right,pad_up,curs_up,pad_down,
      pop,again,exit,back_space,retour,
      copy,tpast,grow,move,hold,cut,undo,help,
      funct1,funct2,funct3,funct4,funct5,
      funct6,funct7,funct8,funct9,funct10,funct11,funct12,funct0,lf
     ,sfunct0,sfunct1,sfunct2,sfunct3,sfunct4,sfunct5
     ,sfunct6,sfunct7,sfunct8,sfunct9
     ,sfunct10,sfunct11,sfunct12
     ,smarg_right,spad_left,scurs_down,spad_right
     ,scurs_left,snext_window
     ,scurs_right,spad_up,scurs_up,spad_down
     ,sagain,sread,spop,bell,redraw,resize;
  } call(keyboa)
#ifdef apollo
 #attribute[section(call(keyboa))]
#endif
;
extern struct keyboard_CC call(keyboa) ;
/*c=======================================================================*/
