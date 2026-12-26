**free

ctl-opt dftactgrp(*no) decedit('0,'); // decedit('0,'): Dezimalformat mit Komma als Dezimaltrenner.

dcl-f  CSVFILE                    disk usage(*input) rename(CSVFILE: CSVFILER); //lesen
dcl-f  OBSTPF                     disk usage(*output: *update: *delete) keyed;

dcl-pr CSVParser                  ind; //liefert boolean
  String                          like(z_String) value options(*trim); //eingabezeile getrimmt
  Result                          likeds(z_CSVResult); //rückgabe
end-pr;

dcl-pr IsVldAmount                ind; //prüft erlaubte zeichen?
  String                          varchar(30) value options(*trim);
end-pr;

dcl-pr CvtToDec                   packed(30: 9);
  String                          varchar(30) value options(*trim);
  MaxIntLen                       uns(3) value; //0 bis 999
end-pr;

dcl-ds z_CSVResult                qualified template inz;
  MaxIdx                          uns(5);
  Chunk                           like(z_String) dim(1024);
end-ds;

dcl-s  z_String                   varchar(1024) template; //speichert keine dateien

dcl-ds i_CSVFILE                  likerec(CSVFILER: *input) inz;
dcl-ds i_OBSTPF                   likerec(OBSTPFR: *input) inz;
dcl-ds o_OBSTPF                   likerec(OBSTPFR: *output) inz;

dcl-ds d_CSVResult                likeds(z_CSVResult) inz(*likeds);

dcl-s  f_Init                     ind;

dcl-c  VLD_CHARS                  '0123456789,';

// ----------------------------------------------------------------------------
// Main Program
// ----------------------------------------------------------------------------

SetLL *start CSVFILE;// curser vor dem ersten satz
Read CSVFILE i_CSVFILE;

DoW not %eof; //bis dateiende

  If CSVParser(i_CSVFILE.DATEN: d_CSVResult);

    If d_CSVResult.MaxIdx = 4 and %len(d_CSVResult.Chunk(1)) > 0 and IsVldAmount(d_CSVResult.Chunk(3)) 
    and %len(d_CSVResult.Chunk(4)) = 1 
    and %check('0123456789': d_CSVResult.chunk(4)) = 0;
    

      If not f_Init; // wenn nicht gestartet
        //ClrOutFile(); //lösch alles
        f_Init = *on; //aber nur einmal
      EndIf;

      Clear o_OBSTPF; //  tabelle leeren
      o_OBSTPF.ARTNR = d_CSVResult.Chunk(1);
      o_OBSTPF.ARTBEZ = d_CSVResult.Chunk(2);
      o_OBSTPF.KPREIS = CvtToDec(d_CSVResult.Chunk(3): 5);
      o_OBSTPF.QUALKLS = CvtToDec(d_CSVResult.Chunk(4): 1);

      Chain o_OBSTPF.ARTNR OBSTPF i_OBSTPF; //suche den satz artnr  in obstpf, schreib den in i_obstpf

      If %found; //wenn gefunden
        Update OBSTPFR o_OBSTPF;
      Else;
        Write OBSTPFR o_OBSTPF;
      EndIf;

    EndIf;

  EndIf;

  Read CSVFILE i_CSVFILE;
EndDo;

*inLR = *on;

// ----------------------------------------------------------------------------
// CSV Parsing
// ----------------------------------------------------------------------------
dcl-proc CSVParser;

  dcl-pi *n                       ind;
    p_String                      like(z_String) value options(*trim);
    p_CSVResult                   likeds(z_CSVResult);
  end-pi;

  dcl-ds d_String                 qualified inz;
    Char                          char(1) dim(%len(p_String: *max));
  end-ds;

  dcl-s  w_Idx                    uns(5);
  dcl-s  w_ChunkIdx               uns(5) inz(1);
  dcl-s  w_Len                    uns(5);
  dcl-s  f_InsideHK               ind;

  Monitor;

    Clear p_CSVResult;

    w_Len = %len(p_String);

    d_String = p_String;

    For w_Idx = 1 To w_Len;

      Select;

      When d_String.Char(w_Idx) = '"';
        If w_Idx < w_Len and d_String.Char(w_Idx + 1) = '"' and f_InsideHK;
          p_CSVResult.Chunk(w_ChunkIdx) += d_String.Char(w_Idx);
        EndIf;

        f_InsideHK = not f_InsideHK;

      When d_String.Char(w_Idx) = ';' and not f_InsideHK;
        w_ChunkIdx += 1;
        p_CSVResult.MaxIdx += 1;

      Other;
        p_CSVResult.Chunk(w_ChunkIdx) += d_String.Char(w_Idx);

      EndSl;

    EndFor;

    If %len(p_CSVResult.Chunk(w_ChunkIdx)) > 0;
      p_CSVResult.MaxIdx += 1;
    EndIf;

    If f_insideHK;
      Return *off;
    EndIf;

    Return *on;
    

  On-Error;
    Return *off;
  EndMon;

end-proc;

// ----------------------------------------------------------------------------
// Prüfen ob alle Zeichen erlaubt sind (0-9,Komma)
// ----------------------------------------------------------------------------
dcl-proc IsVldAmount;

  dcl-pi *n                        ind;
    p_String                       varchar(30) value options(*trim);
  end-pi;

 Monitor;
    If %len(p_String) = 0;
      Return *off;
    EndIf;

    If %scan(',': p_String) > 0;
      If %scan(',': p_String) = 1;
        Return *off;
      EndIf;

      If %scan(',': p_String) = %len(p_String);
        Return *off;
      EndIf;

      If %scan(',': p_String: %scan(',': p_String) + 1) > 0;
        Return *off;
      EndIf;
    EndIf;

    Return (%check(VLD_CHARS: p_String) = 0);

  On-Error;
    Return *off;
  EndMon;
end-proc;

// ----------------------------------------------------------------------------
// Konvertieren von String nach Dezimalzahl
// ----------------------------------------------------------------------------
dcl-proc CvtToDec;

  dcl-pi *n                     packed(30: 9);
    p_String                    varchar(30) value options(*trim);
    p_MaxIntLen                 uns(3) value;
  end-pi;

  dcl-ds d_String               qualified inz;
    Char                        char(1) dim(30);
  end-ds;

  dcl-s  w_Idx                  uns(3);
  dcl-s  w_Len                  uns(3);
  dcl-s  w_IntLen               uns(3);
  dcl-s  w_Mult                 int(3) inz(1);
  dcl-s  w_DecA                 varchar(30);
  dcl-s  w_DecWert              packed(30: 9);
  dcl-s  f_CommaExist           ind;

  Monitor;

    w_Len = %len(p_String);

    If w_Len = 0;
      Return 0;
    EndIf;

    If %subst(p_String: 1: 1) = '-' or %subst(p_String: w_Len: 1) = '-';
      w_Mult = -1;
    EndIf;

    d_String = p_String;

    For w_Idx = 1 To w_Len;

      Select;

      When %check(VLD_CHARS: d_String.Char(w_Idx)) > 0;

      When d_String.Char(w_Idx) = ',' and f_CommaExist;

      When d_String.Char(w_Idx) = ',';
        f_CommaExist = *on;
        w_DecA += d_String.Char(w_Idx);

      Other;
        w_DecA += d_String.Char(w_Idx);

        If not f_CommaExist;
          w_IntLen += 1;
        EndIf;

      EndSl;

    EndFor;

    If w_IntLen > p_MaxIntLen;
      w_DecA = %subst(w_DecA: w_IntLen - p_MaxIntLen + 1);
    EndIf;

    w_DecWert = %dec(w_DecA: 30: 9);

    Return w_DecWert * w_Mult;

  On-Error;
    Return 0;
  EndMon;

end-proc;

// ----------------------------------------------------------------------------
// Alle Sätze in Ausgabedatei löschen
// ----------------------------------------------------------------------------
dcl-proc ClrOutFile;

  Monitor;

    SetLL *loval OBSTPF;
    Read OBSTPF;

    DoW not %eof;
      Delete OBSTPFR;
      Read OBSTPF;
    EndDo;

   On-Error;
   EndMon;

end-proc;

