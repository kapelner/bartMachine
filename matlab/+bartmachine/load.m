function model = load(path, varargin)
%bartmachine.load A model from a file that save, or this engine in another language, wrote.
%   model = bartmachine.load(path, 'Classes', {'no', 'yes'}) also gives the two labels of a classification, which the file does not hold.
%
%   See also bartmachine.fromBytes, bartmachine.BartMachine.
file = fopen(path, 'r');
if file < 0, error('bartmachine:file', 'cannot read %s', path); end
bytes = fread(file, Inf, '*uint8')';
fclose(file);
model = bartmachine.fromBytes(bytes, varargin{:});
end
