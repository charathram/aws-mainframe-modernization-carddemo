      ******************************************************************
      * Program     : COCRDDLC.CBL
      * Application : CardDemo
      * Type        : CICS COBOL Program
      * Function    : Soft-delete (deactivate) a credit card.
      *               - REWRITE CARDDAT with CARD-ACTIVE-STATUS = 'N'
      *               - DELETE the matching CCXREF row
      *               - Leave TRANSACT untouched (audit trail preserved)
      ******************************************************************
      * Copyright Amazon.com, Inc. or its affiliates.
      * All Rights Reserved.
      *
      * Licensed under the Apache License, Version 2.0 (the "License").
      * You may not use this file except in compliance with the License.
      * You may obtain a copy of the License at
      *
      *    http://www.apache.org/licenses/LICENSE-2.0
      *
      * Unless required by applicable law or agreed to in writing,
      * software distributed under the License is distributed on an
      * "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND,
      * either express or implied. See the License for the specific
      * language governing permissions and limitations under the License
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. COCRDDLC.
       AUTHOR.     AWS.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.

       DATA DIVISION.
      *----------------------------------------------------------------*
      *                     WORKING STORAGE SECTION
      *----------------------------------------------------------------*
       WORKING-STORAGE SECTION.

       01 WS-VARIABLES.
         05 WS-PGMNAME                 PIC X(08) VALUE 'COCRDDLC'.
         05 WS-TRANID                  PIC X(04) VALUE 'CCDE'.
         05 WS-MESSAGE                 PIC X(80) VALUE SPACES.
         05 WS-CARDDAT-FILE            PIC X(08) VALUE 'CARDDAT '.
         05 WS-CCXREF-FILE             PIC X(08) VALUE 'CCXREF  '.
         05 WS-CARD-NUM                PIC X(16) VALUE SPACES.
         05 WS-ERR-FLG                 PIC X(01) VALUE 'N'.
           88 ERR-FLG-ON                         VALUE 'Y'.
           88 ERR-FLG-OFF                        VALUE 'N'.
         05 WS-RESP-CD                 PIC S9(09) COMP VALUE ZEROS.
         05 WS-REAS-CD                 PIC S9(09) COMP VALUE ZEROS.
         05 WS-CARD-FETCHED-FLG        PIC X(01) VALUE 'N'.
           88 CARD-FETCHED-YES                   VALUE 'Y'.
           88 CARD-FETCHED-NO                    VALUE 'N'.

       COPY COCOM01Y.

       COPY COCRDDL.

       COPY CVACT02Y.
       COPY CVACT03Y.

       COPY COTTL01Y.
       COPY CSDAT01Y.
       COPY CSMSG01Y.
       COPY CSUSR01Y.

       COPY DFHAID.
       COPY DFHBMSCA.

      *----------------------------------------------------------------*
      *                        LINKAGE SECTION
      *----------------------------------------------------------------*
       LINKAGE SECTION.
       01  DFHCOMMAREA.
         05  LK-COMMAREA                           PIC X(01)
             OCCURS 1 TO 32767 TIMES DEPENDING ON EIBCALEN.

      *----------------------------------------------------------------*
      *                       PROCEDURE DIVISION
      *----------------------------------------------------------------*
       PROCEDURE DIVISION.
       MAIN-PARA.

           SET ERR-FLG-OFF      TO TRUE
           SET CARD-FETCHED-NO  TO TRUE

           MOVE SPACES TO WS-MESSAGE
                          ERRMSGO  OF CCRDDLAO
                          INFOMSGO OF CCRDDLAO

           IF EIBCALEN = 0
               MOVE 'COSGN00C' TO CDEMO-TO-PROGRAM
               PERFORM RETURN-TO-PREV-SCREEN
           ELSE
               MOVE DFHCOMMAREA(1:EIBCALEN) TO CARDDEMO-COMMAREA
               IF NOT CDEMO-PGM-REENTER
                   SET CDEMO-PGM-REENTER    TO TRUE
                   MOVE LOW-VALUES          TO CCRDDLAO
                   MOVE -1       TO CARDSIDL OF CCRDDLAI
                   IF CDEMO-CARD-NUM NOT = ZEROS
                       MOVE CDEMO-CARD-NUM TO CARDSIDI OF CCRDDLAI
                       PERFORM PROCESS-ENTER-KEY
                   END-IF
                   PERFORM SEND-CRDDEL-SCREEN
               ELSE
                   PERFORM RECEIVE-CRDDEL-SCREEN
                   EVALUATE EIBAID
                       WHEN DFHENTER
                           PERFORM PROCESS-ENTER-KEY
                       WHEN DFHPF3
                           IF CDEMO-FROM-PROGRAM = SPACES OR LOW-VALUES
                               MOVE 'COCRDLIC' TO CDEMO-TO-PROGRAM
                           ELSE
                               MOVE CDEMO-FROM-PROGRAM TO
                                    CDEMO-TO-PROGRAM
                           END-IF
                           PERFORM RETURN-TO-PREV-SCREEN
                       WHEN DFHPF4
                           PERFORM CLEAR-CURRENT-SCREEN
                       WHEN DFHPF5
                           PERFORM DELETE-CARD-INFO
                       WHEN DFHPF12
                           MOVE 'COCRDLIC' TO CDEMO-TO-PROGRAM
                           PERFORM RETURN-TO-PREV-SCREEN
                       WHEN OTHER
                           MOVE 'Y'                       TO WS-ERR-FLG
                           MOVE CCDA-MSG-INVALID-KEY      TO WS-MESSAGE
                           PERFORM SEND-CRDDEL-SCREEN
                   END-EVALUATE
               END-IF
           END-IF

           EXEC CICS RETURN
                     TRANSID (WS-TRANID)
                     COMMAREA (CARDDEMO-COMMAREA)
           END-EXEC.

      *----------------------------------------------------------------*
      *                      PROCESS-ENTER-KEY
      *----------------------------------------------------------------*
       PROCESS-ENTER-KEY.

           PERFORM EDIT-CARD-INPUT

           IF NOT ERR-FLG-ON
               MOVE SPACES TO  ACCTSIDI OF CCRDDLAI
                               CRDSTCDI OF CCRDDLAI
                               CRDNAMEI OF CCRDDLAI
                               EXPDATEI OF CCRDDLAI
               MOVE CARDSIDI OF CCRDDLAI TO WS-CARD-NUM
               PERFORM READ-CARD-FILE
           END-IF.

           IF NOT ERR-FLG-ON
               MOVE CARD-ACCT-ID         TO ACCTSIDI OF CCRDDLAI
               MOVE CARD-ACTIVE-STATUS   TO CRDSTCDI OF CCRDDLAI
               MOVE CARD-EMBOSSED-NAME   TO CRDNAMEI OF CCRDDLAI
               MOVE CARD-EXPIRAION-DATE  TO EXPDATEI OF CCRDDLAI
               PERFORM SEND-CRDDEL-SCREEN
           END-IF.

      *----------------------------------------------------------------*
      *                      EDIT-CARD-INPUT
      *----------------------------------------------------------------*
       EDIT-CARD-INPUT.

           IF CARDSIDI OF CCRDDLAI = SPACES OR LOW-VALUES
               MOVE 'Y'     TO WS-ERR-FLG
               MOVE 'Card Number can NOT be empty...' TO
                               WS-MESSAGE
               MOVE -1       TO CARDSIDL OF CCRDDLAI
               PERFORM SEND-CRDDEL-SCREEN
           ELSE
               MOVE -1       TO CARDSIDL OF CCRDDLAI
           END-IF.

      *----------------------------------------------------------------*
      *                      DELETE-CARD-INFO
      *----------------------------------------------------------------*
       DELETE-CARD-INFO.

           PERFORM EDIT-CARD-INPUT

           IF NOT ERR-FLG-ON
               MOVE CARDSIDI OF CCRDDLAI TO WS-CARD-NUM
               PERFORM READ-CARD-FILE
           END-IF.

           IF NOT ERR-FLG-ON AND CARD-FETCHED-YES
               PERFORM SOFT-DELETE-CARD
               PERFORM DELETE-CARD-XREF
           END-IF.

      *----------------------------------------------------------------*
      *                      RETURN-TO-PREV-SCREEN
      *----------------------------------------------------------------*
       RETURN-TO-PREV-SCREEN.

           IF CDEMO-TO-PROGRAM = LOW-VALUES OR SPACES
               MOVE 'COSGN00C' TO CDEMO-TO-PROGRAM
           END-IF
           MOVE WS-TRANID    TO CDEMO-FROM-TRANID
           MOVE WS-PGMNAME   TO CDEMO-FROM-PROGRAM
           MOVE ZEROS        TO CDEMO-PGM-CONTEXT
           EXEC CICS
               XCTL PROGRAM(CDEMO-TO-PROGRAM)
               COMMAREA(CARDDEMO-COMMAREA)
           END-EXEC.

      *----------------------------------------------------------------*
      *                      SEND-CRDDEL-SCREEN
      *----------------------------------------------------------------*
       SEND-CRDDEL-SCREEN.

           PERFORM POPULATE-HEADER-INFO

           MOVE WS-MESSAGE TO ERRMSGO OF CCRDDLAO

           EXEC CICS SEND
                     MAP('CCRDDLA')
                     MAPSET('COCRDDL')
                     FROM(CCRDDLAO)
                     ERASE
                     CURSOR
           END-EXEC.

      *----------------------------------------------------------------*
      *                      RECEIVE-CRDDEL-SCREEN
      *----------------------------------------------------------------*
       RECEIVE-CRDDEL-SCREEN.

           EXEC CICS RECEIVE
                     MAP('CCRDDLA')
                     MAPSET('COCRDDL')
                     INTO(CCRDDLAI)
                     RESP(WS-RESP-CD)
                     RESP2(WS-REAS-CD)
           END-EXEC.

      *----------------------------------------------------------------*
      *                      POPULATE-HEADER-INFO
      *----------------------------------------------------------------*
       POPULATE-HEADER-INFO.

           MOVE FUNCTION CURRENT-DATE  TO WS-CURDATE-DATA

           MOVE CCDA-TITLE01           TO TITLE01O OF CCRDDLAO
           MOVE CCDA-TITLE02           TO TITLE02O OF CCRDDLAO
           MOVE WS-TRANID              TO TRNNAMEO OF CCRDDLAO
           MOVE WS-PGMNAME             TO PGMNAMEO OF CCRDDLAO

           MOVE WS-CURDATE-MONTH       TO WS-CURDATE-MM
           MOVE WS-CURDATE-DAY         TO WS-CURDATE-DD
           MOVE WS-CURDATE-YEAR(3:2)   TO WS-CURDATE-YY

           MOVE WS-CURDATE-MM-DD-YY    TO CURDATEO OF CCRDDLAO

           MOVE WS-CURTIME-HOURS       TO WS-CURTIME-HH
           MOVE WS-CURTIME-MINUTE      TO WS-CURTIME-MM
           MOVE WS-CURTIME-SECOND      TO WS-CURTIME-SS

           MOVE WS-CURTIME-HH-MM-SS    TO CURTIMEO OF CCRDDLAO.

      *----------------------------------------------------------------*
      *                      READ-CARD-FILE
      *----------------------------------------------------------------*
       READ-CARD-FILE.

           EXEC CICS READ
                DATASET   (WS-CARDDAT-FILE)
                INTO      (CARD-RECORD)
                LENGTH    (LENGTH OF CARD-RECORD)
                RIDFLD    (WS-CARD-NUM)
                KEYLENGTH (LENGTH OF WS-CARD-NUM)
                UPDATE
                RESP      (WS-RESP-CD)
                RESP2     (WS-REAS-CD)
           END-EXEC.

           EVALUATE WS-RESP-CD
               WHEN DFHRESP(NORMAL)
                   SET CARD-FETCHED-YES TO TRUE
                   MOVE 'Press PF5 key to delete this card ...' TO
                                   WS-MESSAGE
                   MOVE DFHNEUTR       TO ERRMSGC  OF CCRDDLAO
               WHEN DFHRESP(NOTFND)
                   MOVE 'Y'     TO WS-ERR-FLG
                   MOVE 'Card Number NOT found...' TO
                                   WS-MESSAGE
                   MOVE -1       TO CARDSIDL OF CCRDDLAI
                   PERFORM SEND-CRDDEL-SCREEN
               WHEN OTHER
                   DISPLAY 'RESP:' WS-RESP-CD 'REAS:' WS-REAS-CD
                   MOVE 'Y'     TO WS-ERR-FLG
                   MOVE 'Unable to lock card for delete...' TO
                                   WS-MESSAGE
                   MOVE -1       TO CARDSIDL OF CCRDDLAI
                   PERFORM SEND-CRDDEL-SCREEN
           END-EVALUATE.

      *----------------------------------------------------------------*
      *                      SOFT-DELETE-CARD
      *  Flip CARD-ACTIVE-STATUS to 'N' and REWRITE the locked record.
      *  CARDDAT is read with UPDATE in READ-CARD-FILE; the record
      *  remains locked until this REWRITE (or a subsequent SYNCPOINT
      *  ROLLBACK) completes.
      *----------------------------------------------------------------*
       SOFT-DELETE-CARD.

           MOVE 'N' TO CARD-ACTIVE-STATUS

           EXEC CICS REWRITE
                DATASET   (WS-CARDDAT-FILE)
                FROM      (CARD-RECORD)
                LENGTH    (LENGTH OF CARD-RECORD)
                RESP      (WS-RESP-CD)
                RESP2     (WS-REAS-CD)
           END-EXEC.

           EVALUATE WS-RESP-CD
               WHEN DFHRESP(NORMAL)
                   CONTINUE
               WHEN OTHER
                   DISPLAY 'RESP:' WS-RESP-CD 'REAS:' WS-REAS-CD
                   EXEC CICS SYNCPOINT ROLLBACK END-EXEC
                   MOVE 'Y'     TO WS-ERR-FLG
                   MOVE 'Unable to deactivate card. Rolled back.' TO
                                   WS-MESSAGE
                   MOVE -1       TO CARDSIDL OF CCRDDLAI
                   PERFORM SEND-CRDDEL-SCREEN
           END-EVALUATE.

      *----------------------------------------------------------------*
      *                      DELETE-CARD-XREF
      *  Remove the card-to-customer/account cross reference so the
      *  card can no longer be resolved by account lookup. NOTFND is
      *  treated as a benign no-op (xref may already be gone).
      *----------------------------------------------------------------*
       DELETE-CARD-XREF.

           EXEC CICS DELETE
                DATASET   (WS-CCXREF-FILE)
                RIDFLD    (WS-CARD-NUM)
                KEYLENGTH (LENGTH OF WS-CARD-NUM)
                RESP      (WS-RESP-CD)
                RESP2     (WS-REAS-CD)
           END-EXEC.

           EVALUATE WS-RESP-CD
               WHEN DFHRESP(NORMAL)
                   PERFORM REPORT-DELETE-SUCCESS
               WHEN DFHRESP(NOTFND)
                   PERFORM REPORT-DELETE-SUCCESS
               WHEN OTHER
                   DISPLAY 'RESP:' WS-RESP-CD 'REAS:' WS-REAS-CD
                   EXEC CICS SYNCPOINT ROLLBACK END-EXEC
                   MOVE 'Y'     TO WS-ERR-FLG
                   MOVE 'Card xref delete failed. Rolled back.' TO
                                   WS-MESSAGE
                   MOVE -1       TO CARDSIDL OF CCRDDLAI
                   PERFORM SEND-CRDDEL-SCREEN
           END-EVALUATE.

      *----------------------------------------------------------------*
      *                      REPORT-DELETE-SUCCESS
      *----------------------------------------------------------------*
       REPORT-DELETE-SUCCESS.

           PERFORM INITIALIZE-ALL-FIELDS
           MOVE SPACES             TO WS-MESSAGE
           MOVE DFHGREEN           TO ERRMSGC  OF CCRDDLAO
           STRING 'Card '          DELIMITED BY SIZE
                  WS-CARD-NUM      DELIMITED BY SIZE
                  ' has been deactivated ...' DELIMITED BY SIZE
             INTO WS-MESSAGE
           PERFORM SEND-CRDDEL-SCREEN.

      *----------------------------------------------------------------*
      *                      CLEAR-CURRENT-SCREEN
      *----------------------------------------------------------------*
       CLEAR-CURRENT-SCREEN.

           PERFORM INITIALIZE-ALL-FIELDS.
           PERFORM SEND-CRDDEL-SCREEN.

      *----------------------------------------------------------------*
      *                      INITIALIZE-ALL-FIELDS
      *----------------------------------------------------------------*
       INITIALIZE-ALL-FIELDS.

           MOVE -1              TO CARDSIDL OF CCRDDLAI
           MOVE SPACES          TO CARDSIDI OF CCRDDLAI
                                   ACCTSIDI OF CCRDDLAI
                                   CRDSTCDI OF CCRDDLAI
                                   CRDNAMEI OF CCRDDLAI
                                   EXPDATEI OF CCRDDLAI
                                   WS-MESSAGE.
