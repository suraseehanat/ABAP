// The camera that reads labels. Owner: module "labels". Until it is written, the dialog of UI5 stands in.
import { BarcodeScannerDialog } from '@ui5/webcomponents-react';

export interface ScannerProps {
  /** Every label that was read, as the raw text of the QR. The same label is reported once until another one was seen. */
  onRead: (text: string) => void;
  /** The camera could not start: 'camera_denied' or 'camera'. */
  onProblem: (code: string) => void;
  /** Keep the picture but do not report labels, for example while a sheet is open. */
  paused?: boolean;
}
export const Scanner = ({ onRead, onProblem }: ScannerProps) =>
  <BarcodeScannerDialog open onScanSuccess={e => onRead(e.detail.text)} onScanError={() => onProblem('camera')} />;
