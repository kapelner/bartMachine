function showSummary(model, line, probRule)
%SHOWSUMMARY R's print(model): the model's summary, from the engine, shown and recorded for doc/check_vignette.py by the line of R's block.
if nargin < 3, probRule = 0.5; end
text = model.summary('ProbRuleClass', probRule);
fprintf('%s', text);
check(line, 'summary', strsplit(regexprep(text, '\n+$', ''), sprintf('\n'), 'CollapseDelimiters', false));
end
