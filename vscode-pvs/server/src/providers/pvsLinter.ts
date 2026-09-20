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
import { PvsTheory, QuickFixReplace } from '../common/serverInterface';


/**
 * literal identifying the type of the argument passed to function fixes
 */
export type FixArgTypeLiteral = "theory" | "datatype" | "quickfix" | "autorewrite";
export type FixArgType = PvsTheory | string | QuickFixReplace;
/**
 * Type of the function for returning fixes
 */
export type FixProvider = (arg?: FixArgType) => CodeAction[];
/**
 * Datatypes for saving a linter rule
 */
export type LinterRules = {
    ruleId: string, // unique identified of the linter rule
    desc?: string, // description of the heuristic
    targetRegEx: RegExp, // regex for identifying the target declaration
    targetMatchIndex: number, // match index to be used in the targetRegEx to extract the target section of code
    preRegEx?: RegExp, // what should be above the target
    postRegEx?: RegExp, // what should be above the target
    msg?: string, // message shown to the user
    severity: DiagnosticSeverity,
    fixArgType?: FixArgTypeLiteral, // literal identifying the type of the argument passed to function fixes
    fixes?: FixProvider
}

export const linterVarRegexp: RegExp = /\b(VAR)\b/gim;
export const linterUnrestrictedTypeRegexp: RegExp = /\b(TYPE)(?!\+)\b/gim;
export const linterAutoRewrite: RegExp = /\b(AUTO_REWRITE)(?![\+-])\b/gim;

/**
 * PVS linter class, identifies anti-patterns, i.e., pieces of code that should be amended
 */
export class PvsLinter {
    /**
     * Linter heuristics
     */
    readonly linter: LinterRules[] = [
        {
            ruleId: "theory-doc",
            targetRegEx: theoryRegexp,
            targetMatchIndex: 1,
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
            ruleId: "datatype-doc",
            targetRegEx: utils.datatypeRegexp,
            targetMatchIndex: 1,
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
        },
        {
            ruleId: "var",
            targetRegEx: utils.varRegexp,
            targetMatchIndex: 0,
            msg: "Avoid using global variables.\nExplanation: Global variables become reserved as implicitly quantified variables across the entire theory, they can lead to confusing type-check errors or accidental binding issues)",
            severity: DiagnosticSeverity.Information
        },
        {
            ruleId: "unrestricted-type",
            targetRegEx: linterUnrestrictedTypeRegexp,
            targetMatchIndex: 1,
            msg: "Replace TYPE with TYPE+\nExplanation: Type definitions should be non-empty.",
            severity: DiagnosticSeverity.Information,
            fixArgType: "quickfix",
            fixes: (quickfix: FixArgType) => [{
                title: `Replace TYPE with TYPE+`,
                kind: CodeActionKind.QuickFix,
                command: {
                    title: `Replace ${(<QuickFixReplace>quickfix).oldText} with ${(<QuickFixReplace>quickfix).newText}`,
                    command: "vscode-pvs.fix-unrestricted-type",
                    arguments: [ quickfix ]
                }
            }]
        },        
        {
            ruleId: "autorewrite",
            targetRegEx: linterAutoRewrite,
            targetMatchIndex: 1,
            msg: "Avoid using AUTO_REWRITE.\nExplanation: AUTO_REWRITE turns on global automation that impacts invisibly on proof scripts. Prefer using rewrite rules in your proof scripts ((rewrite \"lemma_name\")) to keep proof scripts predictable and maintainable.",
            severity: DiagnosticSeverity.Information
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
                    const targetMatchIndex: number = this.linter[i].targetMatchIndex;
                    const doc: TextDocument = TextDocument.create("doc", "PVS", 0, content);
                    const regexMatchIndex: number = match.index;
                    const matchStart: Position = doc.positionAt(regexMatchIndex);
                    const matchEnd: Position = doc.positionAt(regexMatchIndex + match[targetMatchIndex].length);
                    const rangeAbove: Range = {
                        start: { line: 0, character: 0 }, 
                        end: matchStart
                    };
                    const textAbove: string = document.getText(rangeAbove); //linesAbove.join("\n");
                    // TODO: the following code should be rewritten in a more generic form to accommodate both pre and post regex
                    const success: boolean = this.linter[i].preRegEx ? this.linter[i].preRegEx.test(textAbove) : false;
                    if (!success) {
                        const range: Range = {
                            start: matchStart,
                            end: matchEnd
                        };
                        diag.push({
                            severity: this.linter[i].severity,
                            range,
                            message: this.linter[i].msg,
                            source: `PVS Linter`,
                            code: i
                        });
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