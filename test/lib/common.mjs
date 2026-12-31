export {
  module_test,
  make_function_test,
  make_class_test,
  make_lazy,
  apply_rule,
  apply_rules,
  apply_rules_and_collect_errors
}

import * as ast from 'node:assert';
import * as cmn from '#lib/common.mjs';

async function module_test({module_path, suite_path}) {
  console.log(`START MODULE TEST ${module_path}`);
  const module = await import(module_path);
  const suite = (await import(suite_path)).suite;
  const warnings = {};
  for (const [k, v] of Object.entries(module)) {
    if (suite.skip && suite.skip[k]) continue;
    const test = suite.tests[k];
    if (test === undefined) {
      if (warnings[module_path] === undefined) {
        warnings[module_path] = [];
      }
      warnings[module_path].push(k);
      continue;
    }
    switch (test.type) {
      case _CONSTANTS.TEST_TYPE.CLASS:
        await _class_test({
          test_class: v,
          test_cases: test.cases
        });
        break;
      case _CONSTANTS.TEST_TYPE.FUNCTION:
        await _function_test({
          test_func: v,
          test_cases: test.cases
        });
        break;
      default:
        throw new cmn.DeveloperError('test/lib/common.mjs', 'module_test', `Unexpected test type for test case.\n  Test type: ${test.type}\n  Test case: ${k}`);
    }
  }
  if (!cmn.is_array_empty(Object.keys(warnings))) {
    console.log('WARNING: Found unhandled exports');
    for (const [module_path, untested_exports] of Object.entries(warnings)) {
      console.log(`-- ${module_path}`);
      for (const untested_export of untested_exports) {
        console.log(`---- ${untested_export}`);
      }
    }
  }
  console.log(`END MODULE TEST ${module_path}`);
}

function make_function_test(test_cases) {
  return {
    type: _CONSTANTS.TEST_TYPE.FUNCTION,
    cases: test_cases
  };
}

function make_class_test(test_cases) {
  return {
    type: _CONSTANTS.TEST_TYPE.CLASS,
    cases: test_cases
  };
}

async function make_lazy({call, args}) {
  const lazy = async () => await call(...await _delazy(cmn.deep_copy(args)));
  lazy.__lazy__ = _CONSTANTS.LAZY_ID;
  return lazy;
}

async function apply_rule({actual, case_context}) {
  return apply_rules({
    actual: (src, cxt) => [actual(src, cxt)],
    case_context: case_context
  });
}

async function apply_rules({actual, case_context}) {
  const [target, _] = await apply_rules_and_collect_errors({
    actual: actual,
    case_context: case_context
  });
  return target;
}

async function apply_rules_and_collect_errors({actual, case_context}) {
  let {source, target} = case_context;
  if (!cmn.is_array(source)) {
    source = [source];
  }
  const failures = [];
  for (const src of source) {
    for (const transform of actual(src, src['__context__'])) {
      const failure = transform(target);
      if (failure !== null) {
        failures.push(failure);
      }
    }
  }
  return [target, failures];
}

async function _delazy(args) {
  return await Promise.all(args.map(async (arg) => {
    arg = await arg;
    if (!cmn.is_missing(arg) && arg.__lazy__ === _CONSTANTS.LAZY_ID) {
      return await arg();
    }
    return arg;
  }));
}

async function _class_test({test_class, test_cases}) {
  const class_name = test_class.name;
  console.log(`Running tests for ${class_name}`);
  for (let case_name of Object.keys(test_cases)) {
    console.log(`-- Running ${case_name}`);
    const tc = test_cases[case_name];
    if (tc.config_loader) {
      await tc.config_loader();
    }
    if (!cmn.is_missing(tc.class_constructor) && !cmn.is_missing(tc.injected)) {
      throw new cmn.DeveloperError('test/lib/common.mjs', '_class_test',
        `Test case may define either 'class_constructor' or 'injected', but not both.\n  Test case: ${case_name}`);
    }
    let obj = test_class;
    if (!cmn.is_missing(tc.class_constructor)) {
      try {
        obj = new test_class(...await _delazy(cmn.deep_copy(tc.class_constructor.args)));
        if (!cmn.is_missing(tc.class_constructor.expected)) {
          _test_deep(obj, tc.class_constructor.expected);
        }
      } catch (err) {
        const err_object = tc.class_constructor.expected;
        if (!cmn.is_missing(err_object)
            && (!cmn.is_function(err_object) || !(err instanceof err_object))) {
          throw err;
        }
      }
      console.log(`------ class_constructor passed`);
    } else if (!cmn.is_missing(tc.injected)) {
      obj = new test_class();
      for (const key of Object.keys(tc.injected)) {
        if (!Object.hasOwn(obj, key)) {
          throw new cmn.DeveloperError('test/lib/common.mjs', '_class_test',
            `Injector property '${key}' does not exist on class ${class_name}.\n  Test case: ${case_name}`);
        }
        obj[key] = cmn.deep_copy(tc.injected[key]);
      }
    }
    if (cmn.is_missing(tc.steps)) {
      tc.steps = [];
    }
    for (let step of tc.steps) {
      const action_count = Number(!cmn.is_missing(step.method))
        + Number(!cmn.is_missing(step.get))
        + Number(!cmn.is_missing(step.set));
      if (action_count !== 1) {
        throw new cmn.DeveloperError('test/lib/common.mjs', '_class_test',
          `Step must define exactly one of 'method', 'get', or 'set'.\n  Test case: ${case_name}`);
      }
      let step_label;
      try {
        if (!cmn.is_missing(step.method)) {
          step_label = step.method;
          const actual = obj[step.method](...await _delazy(cmn.deep_copy(step.args)));
          _test_deep(actual, step.expected);
        } else if (!cmn.is_missing(step.get)) {
          step_label = `get ${step.get}`;
          _test_deep(obj[step.get], step.expected);
        } else {
          step_label = `set ${step.set}`;
          obj[step.set] = cmn.deep_copy(step.value);
          if (!cmn.is_missing(step.expected)) {
            _test_deep(obj[step.set], step.expected);
          }
        }
      } catch (err) {
        const err_object = step.expected;
        if (!cmn.is_function(err_object) || !(err instanceof err_object)) {
          throw err;
        }
      }
      console.log(`------ ${step_label} passed`);
    }
    console.log(`--- ${case_name} passed`);
  }
  console.log(`${class_name} passed`);
}

async function _function_test({test_func, test_cases}) {
  const test_name = test_func.name;
  console.log(`Running tests for ${test_name}`);
  for (let case_name of Object.keys(test_cases)) {
    const tc = test_cases[case_name];
    console.log(`--- Running test case ${case_name}`);
    try {
      let actual = await _run_case({
        test_func: test_func,
        test_case: tc,
        case_name: case_name
      });
      if (tc.post) {
        actual = await tc.post({
          actual: actual,
          case_context: tc.context
        });
      }
      _test_deep(actual, tc.expected);
    } catch (err) {
      const err_object = tc.expected;
      if (!cmn.is_function(err_object) || !(err instanceof err_object)) {
        throw err;
      }
    }
    console.log(`--- Test case ${case_name} passed`);
  }
  console.log(`${test_name} passed`);
}

async function _run_case({test_func, test_case, case_name}) {
  if (test_case.config_loader) {
    await test_case.config_loader();
  }
  return await test_func(...await _delazy(cmn.deep_copy(test_case.args)));
}

function _test_deep(ac, ex) {
  try {
    _testDeep(ac, ex);
  } catch(err) {
    console.log(JSON.stringify(err.trace,null,2));
    err = removeTrace(err);
    throw err;
  }
}

function _testDeep(ac, ex, permissive=false) {
  try {
    if (cmn.is_array(ac) && cmn.is_array(ex)) {
      testArray(ac, ex);
    } else if (cmn.is_object(ac) && cmn.is_object(ex)) {
      let aco = ac;
      if (Symbol.iterator in aco) {
        aco = Object.fromEntries(aco);
      }
      _testObject(aco, ex);
    } else {
      if (typeof(ex) === 'string' && ex.startsWith('*')) return true;
      ast.strictEqual(ac, ex);
    }
    return true;
  } catch(err) {
    if (permissive) return false;
    err = addTrace(err, ac, ex);
    throw err;
  }
}

function _testObject(ac, ex) {
  const acks = Object.keys(ac);
  const exks = Object.keys(ex);
  ast.strictEqual(acks.length, exks.length);
  for (let exk of exks) {
    if (!exk.startsWith('*') &&
        !acks.includes(exk)) {
      ast.fail(); // A non-wildcard key does not appear in the actual keys
    }
  }

  const acksLeft = new Set(acks);
  const wildcards = [];
  for (let i = 0; i < acks.length; i++) {
    const ack = acks[i];
    const exk = exks[i];
    if (exk.startsWith('*')) {
      wildcards.push(exk);
    }

    const acv = ac[ack];
    const exv = ex[ack];
    if (exv !== undefined) {
      _testDeep(acv, exv);
      acksLeft.delete(ack);
    }
  }

  for (let exk of wildcards) {
    for (let ack of acksLeft) {
      if (_testDeep(ac[ack], ex[exk], true)) {
        acksLeft.delete(ack);
        break;
      }
    }
  }

  if (acksLeft.size > 0) {
    ast.fail(); // There was an unmatched wildcard
  }
}

function testArray(ac, ex) {
  try {
    ast.strictEqual(ac.length, ex.length);
  } catch(err) {
    err = addTrace(err, ac, ex);
    throw err;
  }
  for (let i = 0; i < ac.length; i++) {
    _testDeep(ac[i], ex[i]);
  }
}

function addTrace(err, ac, ex) {
  if (err.depth === undefined) {
    err.depth = 0;
    err.trace = {};
  }

  err.trace[err.depth] = {
    actual: ac,
    expected: ex
  }

  err.depth++;
  return err;
}

function removeTrace(err) {
  err.depth = undefined;
  err.trace = undefined;
  return err;
}

const _CONSTANTS = Object.freeze({
  LAZY_ID: Symbol('translator-test-lib'),
  TEST_TYPE: {
    CLASS: 'class',
    FUNCTION: 'function'
  }
});
