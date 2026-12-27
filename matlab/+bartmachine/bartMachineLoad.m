function model = bartMachineLoad(path, varargin)
%bartmachine.bartMachineLoad A model from a file that bartMachineSave, or this engine in another language, wrote.
%   model = bartmachine.bartMachineLoad(path, 'Classes', {'no', 'yes'}) also gives the two labels of a classification, for a file
%   that has none (see bartmachine.fromBytes).
%
%   See also bartmachine.fromBytes, bartmachine.BartModel.
file = fopen(path, 'r');
if file < 0, error('bartmachine:file', 'cannot read %s', path); end
bytes = fread(file, Inf, '*uint8')';
fclose(file);
model = bartmachine.fromBytes(bytes, varargin{:});
end
