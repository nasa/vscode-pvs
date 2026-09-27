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
import * as fsUtils from '../common/fsUtils';
import { commentRegexp, theoryRegexp } from '../common/languageUtils';
import { FileDescriptor, PvsTheory, QuickFixReplace } from '../common/serverInterface';


/**
 * literal identifying the type of the argument passed to function fixes
 */
export type FixArgTypeLiteral = "theory" | "datatype" | "quickfix" | "autorewrite";
export type FixArgType = PvsTheory | string | QuickFixReplace;
/**
 * Function for returning fixes
 */
export type FixProvider = (arg?: FixArgType) => CodeAction[];
/**
 * Function for identifying PVS code needing linting
 */
export type LinterTargetDetector = (doc: TextDocument) => Diagnostic[];
/**
 * Datatypes for saving a linter rule
 */
export type RuleId = "theory-doc" | "datatype-doc" | "var" | "unrestricted-type" | "autorewrite";
export type LinterRules = {
    ruleId: RuleId, // unique identified of the linter rule
    desc?: string, // description of the heuristic
    targetRegEx: RegExp, // regex for identifying the target declaration
    targetMatchIndex: number, // match index to be used in the targetRegEx to extract the target section of code
    preRegEx?: RegExp, // what should be above the target
    orPostRegEx?: RegExp, // or what could be below the target
    andPostRegEx?: RegExp, // and what should be below the target
    msg?: string, // message shown to the user
    severity: DiagnosticSeverity
};
/**
 * Variable shadowing result
 */
export interface ShadowingResult {
    shadowedVariable: string;
    expressionType: string;
    fullMatchString: string;
    range: Range;
};

export const linterUnrestrictedTypeRegexp: RegExp = /\b(TYPE)(?!\+)\b/gim;
export const linterAutoRewrite: RegExp = /\b(AUTO_REWRITE)(?![\+-])\s+([\w\w]+)\b/gim;
export const linterCommentRegexp: RegExp = /[\n\r]*%.+/gm; // pvs comment line

export const linterSource: string = "PVS Linter";

/**
 * PVS linter class, identifies anti-patterns, i.e., pieces of code that should be amended
 */
export class PvsLinter {
    /**
     * Linter heuristics
     */
    readonly linterRegExRules: LinterRules[] = [
        {
            ruleId: "theory-doc",
            targetRegEx: theoryRegexp,
            targetMatchIndex: 1,
            preRegEx: linterCommentRegexp,
            orPostRegEx: linterCommentRegexp,
            msg: "Theories should be preceeded by proper documentation",
            severity: DiagnosticSeverity.Information
        },
        {
            ruleId: "datatype-doc",
            targetRegEx: utils.datatypeRegexp,
            targetMatchIndex: 1,
            preRegEx: linterCommentRegexp,
            msg: "Data types should be preceeded by proper documentation",
            severity: DiagnosticSeverity.Information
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
            msg: "Type definitions should be non-empty",
            severity: DiagnosticSeverity.Information
        },
        {
            ruleId: "autorewrite",
            targetRegEx: linterAutoRewrite,
            targetMatchIndex: 0,
            msg: "Avoid using AUTO_REWRITE.\nExplanation: AUTO_REWRITE turns on global automation that impacts invisibly on proof scripts. Prefer using rewrite rules in your proof scripts, e.g., ((rewrite \"lemma_name\")), to keep proof scripts more predictable and maintainable.",
            severity: DiagnosticSeverity.Information
        },
        // {
        //     ruleId: "args-shadowing",
        //     targetDetector: detectPVSFunctionArgumentShadowing,
        //     msg: "Avoid variable shadowing.\nExplanation: Variable shadowing reduces readability and can result in specification errors when the inner bound variable is accidentally referenced instead of the intended outer bound variable.",
        //     severity: DiagnosticSeverity.Information
        // }
    ];
    /**
     * Linter Fixes
     */
    getFixes (desc: { linterRule: string, document: TextDocument, diag: Diagnostic }): CodeAction[] {
        let fixes: CodeAction[] = [];
        const contextFolder: string = fsUtils.getContextFolder(desc.document.uri);
        const fileName: string = fsUtils.getFileName(desc.document.uri);
        const fileExtension: string = fsUtils.getFileExtension(desc.document.uri);
        const fdesc: FileDescriptor = {
            contextFolder, 
            fileName, 
            fileExtension,
            fileContent: desc.document.getText()
        };
        switch (desc?.linterRule) {
            case "theory-doc": {
                const theoryName: string = desc.document.getText(desc.diag.range);
                const theory: PvsTheory = {
                    ...fdesc,
                    theoryName,
                    line: desc.diag.range.start.line
                };
                fixes = [{
                    title: `Add documentation to theory ${theoryName}`,
                    kind: CodeActionKind.QuickFix,
                    command: {
                        title: `Document theory ${theoryName}`,
                        command: "vscode-pvs.document-theory",
                        arguments: [ theory ]
                    }
                }];
                break;
            }
            case "datatype-doc": {
                const dataTypeName: string = desc.document.getText(desc.diag.range);
                fixes = [{
                    title: `Add documentation to ${dataTypeName}`,
                    kind: CodeActionKind.QuickFix,
                    command: {
                        title: `Document ${dataTypeName}`,
                        command: "vscode-pvs.document-datatype",
                        arguments: [ dataTypeName ]
                    }
                }];
                break;
            }
            case "unrestricted-type": {
                const oldText: string = desc.document.getText(desc.diag.range);
                const newText: string = `${oldText}+`;
                const quickfix: QuickFixReplace = {
                    ...fdesc,
                    range: desc.diag.range,
                    oldText,
                    newText
                };
                fixes = [{
                    title: `Replace ${oldText} with ${newText}`,
                    kind: CodeActionKind.QuickFix,
                    command: {
                        title: `Replace ${oldText} with ${newText}`,
                        command: "vscode-pvs.fix-unrestricted-type",
                        arguments: [ quickfix ]
                    }
                }];
                break;
            }
            default: {}
        }
        return fixes;
    }

    /**
     * Utility function provides basic diagnostics
     */
    provideBasicDiagnostics (document: TextDocument): Diagnostic[] {
        let diag: Diagnostic[] = [];
        const content: string = document.getText().replace(utils.commentRegexp, "");
        let match: RegExpMatchArray = null;
        for (let i = 0; i < this.linterRegExRules.length; i++) {
            while (match = this.linterRegExRules[i].targetRegEx.exec(content)) {
                if (match?.length > 1) {
                    const targetMatchIndex: number = this.linterRegExRules[i].targetMatchIndex;
                    const doc: TextDocument = TextDocument.create("doc", "PVS", 0, content);
                    const regexMatchIndex: number = match.index;
                    const matchStart: Position = doc.positionAt(regexMatchIndex);
                    const matchEnd: Position = doc.positionAt(regexMatchIndex + match[targetMatchIndex].length);
                    const rangeAbove: Range = {
                        start: { line: 0, character: 0 }, 
                        end: matchStart
                    };
                    const textAbove: string = document.getText(rangeAbove);
                    const maxDocBelow: number = 400;
                    const rangeBelow: Range = {
                        start: doc.positionAt(regexMatchIndex + match[0].length), 
                        end: doc.positionAt(regexMatchIndex + match[0].length + maxDocBelow)
                    };
                    const textBelow: string = document.getText(rangeBelow);
                    const success: boolean = (this.linterRegExRules[i].preRegEx ? this.linterRegExRules[i].preRegEx.test(textAbove) : false)
                        || (this.linterRegExRules[i].orPostRegEx ? this.linterRegExRules[i].orPostRegEx.test(textBelow) : false);
                    if (!success) {
                        const range: Range = {
                            start: matchStart,
                            end: matchEnd
                        };
                        diag.push({
                            severity: this.linterRegExRules[i].severity,
                            range,
                            message: this.linterRegExRules[i].msg,
                            source: linterSource,
                            code: this.linterRegExRules[i].ruleId
                        });
                    }
                }
            }
        }
        return diag;
    }
    /**
     * main API, provides linter diagnostics
     */
    provideDiagnostics(document: TextDocument): Diagnostic[] {
        const basicDiag: Diagnostic[] = this.provideBasicDiagnostics(document);
        return basicDiag;
    }
}