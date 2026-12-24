function devices = bartMachineGpuDevices()
%bartmachine.bartMachineGpuDevices The GPUs of this computer (R's bart_machine_gpu_devices()).
%   A struct array, the best first and empty without the GPU library: name, vendor, backend, precision ('double' or 'single'), integrated (part of the
%   processor, which 'auto' leaves out) and memory in bytes.
%
%   See also bartmachine.setBartMachineGpu.
devices = struct('name', {}, 'vendor', {}, 'backend', {}, 'precision', {}, 'integrated', {}, 'memory', {});
lines = regexp(bartmachine.internal.utf8text(bartmachine.internal.bartmex('gpu_devices')), '\n', 'split');
for i = 1:numel(lines)
    if isempty(lines{i}), continue; end
    v = regexp(lines{i}, '\t', 'split');
    devices(end + 1) = struct('name', v{1}, 'vendor', v{2}, 'backend', v{3}, 'precision', v{4}, 'integrated', strcmp(v{5}, 'true'), 'memory', str2double(v{6})); %#ok<AGROW>
end
end
