/**
 * @module PvsLinter
 * @author Paolo Masci
 * @date 2019.06.18
 * @copyright 
 * Copyright 2019 United States Government as represented by the Administrator 
 * of the National Aeronautics and Space Administration. All Rights Reserved.
 *
 * Disclaimers
 *
 * No Warranty: THE SUBJECT SOFTWARE IS PROVIDED "AS IS" WITHOUT ANY
 * WARRANTY OF ANY KIND, EITHER EXPRESSED, IMPLIED, OR STATUTORY,
 * INCLUDING, BUT NOT LIMITED TO, ANY WARRANTY THAT THE SUBJECT SOFTWARE
 * WILL CONFORM TO SPECIFICATIONS, ANY IMPLIED WARRANTIES OF
 * MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE, OR FREEDOM FROM
 * INFRINGEMENT, ANY WARRANTY THAT THE SUBJECT SOFTWARE WILL BE ERROR
 * FREE, OR ANY WARRANTY THAT DOCUMENTATION, IF PROVIDED, WILL CONFORM TO
 * THE SUBJECT SOFTWARE. THIS AGREEMENT DOES NOT, IN ANY MANNER,
 * CONSTITUTE AN ENDORSEMENT BY GOVERNMENT AGENCY OR ANY PRIOR RECIPIENT
 * OF ANY RESULTS, RESULTING DESIGNS, HARDWARE, SOFTWARE PRODUCTS OR ANY
 * OTHER APPLICATIONS RESULTING FROM USE OF THE SUBJECT SOFTWARE.
 * FURTHER, GOVERNMENT AGENCY DISCLAIMS ALL WARRANTIES AND LIABILITIES
 * REGARDING THIRD-PARTY SOFTWARE, IF PRESENT IN THE ORIGINAL SOFTWARE,
 * AND DISTRIBUTES IT "AS IS."
 *
 * Waiver and Indemnity: RECIPIENT AGREES TO WAIVE ANY AND ALL CLAIMS
 * AGAINST THE UNITED STATES GOVERNMENT, ITS CONTRACTORS AND
 * SUBCONTRACTORS, AS WELL AS ANY PRIOR RECIPIENT.  IF RECIPIENT'S USE OF
 * THE SUBJECT SOFTWARE RESULTS IN ANY LIABILITIES, DEMANDS, DAMAGES,
 * EXPENSES OR LOSSES ARISING FROM SUCH USE, INCLUDING ANY DAMAGES FROM
 * PRODUCTS BASED ON, OR RESULTING FROM, RECIPIENT'S USE OF THE SUBJECT
 * SOFTWARE, RECIPIENT SHALL INDEMNIFY AND HOLD HARMLESS THE UNITED
 * STATES GOVERNMENT, ITS CONTRACTORS AND SUBCONTRACTORS, AS WELL AS ANY
 * PRIOR RECIPIENT, TO THE EXTENT PERMITTED BY LAW.  RECIPIENT'S SOLE
 * REMEDY FOR ANY SUCH MATTER SHALL BE THE IMMEDIATE, UNILATERAL
 * TERMINATION OF THIS AGREEMENT.
 **/

import { Diagnostic, DiagnosticSeverity, Range, Position, CodeAction, CodeActionKind, TextDocument } from 'vscode-languageserver';
import * as utils from '../common/languageUtils';
import { commentRegexp, theoryRegexp } from '../common/languageUtils';
import { PvsTheory } from '../common/serverInterface';


/**
 * literal identifying the type of the argument passed to function fixes
 */
export type FixArgTypeLiteral = "theory" | "datatype";
export type FixArgType = PvsTheory | string;
/**
 * Type of the function for returning fixes
 */
export type FixProvider = (arg: FixArgType) => CodeAction[];
/**
 * Datatypes for saving a linter rule
 */
export type LinterRules = {
    desc?: string, // description of the heuristic
    targetRegEx: RegExp, // regex for identifying the target declaration
    preRegEx?: RegExp, // what should be above the target
    postRegEx?: RegExp, // what should be above the target
    msg?: string, // message shown to the user
    severity: DiagnosticSeverity,
    fixArgType?: FixArgTypeLiteral, // literal identifying the type of the argument passed to function fixes
    fixes?: FixProvider
}

/**
 * PVS linter class, identifies anti-patterns, i.e., pieces of code that should be amended
 */
export class PvsLinter {
    /**
     * Linter heuristics
     */
    readonly linter: LinterRules[] = [
        {
            targetRegEx: theoryRegexp,
            preRegEx: commentRegexp,
            msg: "Theories should be preceeded by proper documentation",
            severity: DiagnosticSeverity.Information,
            fixArgType: "theory",
            fixes: (theory: FixArgType) => [{
                title: `Add documentation to theory ${(<PvsTheory> theory).theoryName}`,
                kind: CodeActionKind.QuickFix,
                command: {
                    title: `Document theory ${(<PvsTheory> theory).theoryName}`,
                    command: "vscode-pvs.document-theory",
                    arguments: [ theory ]
                }
            }]
        },
        {
            targetRegEx: utils.datatypeRegexp,
            preRegEx: commentRegexp,
            msg: "Data types should be preceeded by proper documentation",
            severity: DiagnosticSeverity.Information,
            fixArgType: "datatype",
            fixes: (datatype: FixArgType) => [{
                title: `Add documentation to datatype ${<string> datatype}`,
                kind: CodeActionKind.QuickFix,
                command: {
                    title: `Document datatype ${<string> datatype}`,
                    command: "vscode-pvs.document-datatype",
                    arguments: [ datatype ]
                }
            }]
        }
    ];
    /**
     * Main function, provides linter diagnostics
     */
    provideDiagnostics(document: TextDocument): Diagnostic[] {
        let diag: Diagnostic[] = [];
        let match: RegExpMatchArray = null;
        const content: string = document.getText().replace(utils.commentRegexp, "");
        for (let i = 0; i < this.linter.length; i++) {
            while (match = this.linter[i].targetRegEx.exec(content)) {
                if (match?.length > 1) {
                    const docUp: string = content.substring(0, match.index);
                    const docDown: string = content.substring(match.index);
                    const target: string = docDown.substring(0, match[1].length);
                    const nLinesAbove: number = 
                        match.index > 0 ? 
                            docUp.replace(/\n/g, "").trim().length === 0 ? docUp.length : docUp.split("\n").length
                                : 0;
                    const lines: string[] = document.getText().split("\n");
                    const linesAbove: string[] = lines.slice(0, nLinesAbove);
                    const textAbove: string = linesAbove.join("\n");
                    const targetLine: string = lines[nLinesAbove];
                    if (this.linter[i].preRegEx) {
                        const matchPre: RegExpMatchArray = this.linter[i].preRegEx.exec(textAbove);
                        if (!matchPre) {
                            const line: number = nLinesAbove; // 0-based
                            const character: number = 0; // 0-based
                            const position: Position = { line, character };
                            const range: Range = {
                                start: position,
                                end: { line: position.line, character: target.length }
                            };
                            diag.push({
                                severity: this.linter[i].severity,
                                range,
                                message: this.linter[i].msg,
                                source: `PVS Linter (rule #${i})`,
                                code: i
                            });
                        }
                    }
                }
            }
        }
        return diag;
    }
    /**
     * Utility function, returns linter rules
     */
    getRules (): LinterRules[] {
        return this.linter;
    }
}