"""Aggregate a finite-color memory protocol with at most one external access."""

from collections import Counter
from itertools import permutations
import xml.etree.ElementTree as ET


class Mismatch(Exception):
    pass


def tag(node):
    return node.tag.rsplit('}', 1)[-1]


def require(condition):
    if not condition:
        raise Mismatch


def child(node, name, *, optional=False):
    children = [child for child in node if tag(child) == name]
    if optional and not children:
        return None
    require(len(children) == 1)
    return children[0]


def members(nodes):
    by_id = {node.get('id'): node for node in nodes}
    require(None not in by_id and '' not in by_id and len(by_id) == len(nodes))
    return by_id


def term(node):
    name = tag(node)
    if name in ('structure', 'subterm'):
        require(len(node) == 1)
        return term(node[0])
    if name in ('variable', 'usersort'):
        identifier = node.get('refvariable' if name == 'variable' else 'declaration')
        require(identifier and not len(node))
        return name, identifier
    if name == 'numberconstant':
        require(node.get('value') == '1' and len(node) == 1
                and tag(node[0]) == 'positive' and not len(node[0]))
        return name, 1
    return (name, *(term(child) for child in node))


def unit_value(node):
    value = term(child(node, 'structure'))
    require(len(value) == 3 and value[:2] == ('numberof', ('numberconstant', 1)))
    return value[2]


X = ('variable', 'requester')
Y = ('variable', 'owner')
DOT = ('dotconstant',)
PAIR = ('tuple', X, Y)
RULES = (
    ({'active': X}, {'own': X}, None),
    ({'active': X}, {'queue': X}, None),
    ({'own': X, 'memory': Y}, {'active': X, 'memory': Y}, 'equality'),
    ({'queue': X, 'memory': Y, 'bus': DOT}, {'external': PAIR}, 'inequality'),
    ({'external': PAIR}, {'active': X, 'memory': Y, 'bus': DOT}, None),
)


def matches(rule, expected, roles, variables):
    pre, post, guard = rule
    expected_pre, expected_post, operator = expected
    if any(set(actual) != {roles[role] for role in template}
           for actual, template in ((pre, expected_pre), (post, expected_post))):
        return False

    binding = {}

    def bind(value, pattern):
        if value[0] != pattern[0] or len(value) != len(pattern):
            return False
        if pattern[0] == 'variable':
            name = value[1]
            return name in variables and binding.setdefault(pattern, name) == name
        return all(bind(a, b) for a, b in zip(value[1:], pattern[1:]))

    if not all(bind(actual[roles[role]], pattern)
               for actual, template in ((pre, expected_pre), (post, expected_post))
               for role, pattern in template.items()):
        return False
    if len(set(binding.values())) != len(binding):
        return False
    if operator is None:
        return guard is None
    return (guard is not None and len(guard) == 3 and guard[0] == operator
            and set(guard[1:]) == {('variable', binding[X]), ('variable', binding[Y])})


def roles_of(root):
    require(tag(root) == 'pnml')
    net = child(root, 'net')
    require(net.get('type') == 'http://www.pnml.org/version-2009/grammar/symmetricnet')
    require(all(tag(n) in ('page', 'name', 'declaration', 'toolspecific') for n in net))
    page = child(net, 'page')
    require(all(tag(n) in ('place', 'transition', 'arc', 'name', 'graphics', 'toolspecific') for n in page))
    counts = Counter(tag(node) for node in page)
    require(counts['place'] == 6 and counts['transition'] == 5 and counts['arc'] == 16)
    places = members([n for n in page if tag(n) == 'place'])
    transitions = members([n for n in page if tag(n) == 'transition'])
    arcs = [n for n in page if tag(n) == 'arc']
    require(not places.keys() & transitions.keys())

    declarations = child(child(child(net, 'declaration'), 'structure'), 'declarations')
    require(all(tag(n) in ('namedsort', 'variabledecl') for n in declarations))
    sorts = members([n for n in declarations if tag(n) == 'namedsort'])
    by_kind = {}
    for name, sort in sorts.items():
        require(len(sort) == 1)
        require(tag(sort[0]) not in by_kind)
        by_kind[tag(sort[0])] = name
    enumeration = next((kind for kind in ('cyclicenumeration', 'finiteenumeration')
                        if kind in by_kind), None)
    require(enumeration is not None and set(by_kind) == {enumeration, 'dot', 'productsort'})
    process = by_kind[enumeration]
    domain = sorts[process][0]
    require(len(domain) >= 2 and all(tag(n) == 'feconstant' and not len(n) for n in domain))
    members(domain)
    require(not len(sorts[by_kind['dot']][0]))
    require(term(sorts[by_kind['productsort']][0]) ==
            ('productsort', ('usersort', process), ('usersort', process)))
    variables = members([n for n in declarations if tag(n) == 'variabledecl'])
    require(all(len(v) == 1 and term(v[0]) == ('usersort', process) for v in variables.values()))

    full, empty, special = [], [], {}
    for name, place in places.items():
        require(all(tag(n) in ('name', 'type', 'hlinitialMarking', 'graphics', 'toolspecific')
                    for n in place))
        kind = term(child(child(place, 'type'), 'structure'))
        marking = child(place, 'hlinitialMarking', optional=True)
        if kind == ('usersort', process):
            if marking is None:
                empty.append(name)
            else:
                require(term(child(marking, 'structure')) == ('all', ('usersort', process)))
                full.append(name)
        elif kind == ('usersort', by_kind['dot']):
            require('bus' not in special and marking is not None and unit_value(marking) == DOT)
            special['bus'] = name
        else:
            require(kind == ('usersort', by_kind['productsort']) and 'external' not in special
                    and marking is None)
            special['external'] = name
    require(len(full) == len(empty) == len(special) == 2)

    inputs = {name: {} for name in transitions}
    outputs = {name: {} for name in transitions}
    for arc in arcs:
        require(all(tag(n) in ('name', 'hlinscription', 'graphics', 'toolspecific') for n in arc))
        source, target = arc.get('source'), arc.get('target')
        if source in places and target in transitions:
            side, place = inputs[target], source
        else:
            require(source in transitions and target in places)
            side, place = outputs[source], target
        require(place not in side)
        side[place] = unit_value(child(arc, 'hlinscription'))
    rules = []
    for name, transition in transitions.items():
        require(all(tag(n) in ('name', 'condition', 'graphics', 'toolspecific') for n in transition))
        condition = child(transition, 'condition', optional=True)
        guard = None if condition is None else term(child(condition, 'structure'))
        rules.append((inputs[name], outputs[name], guard))

    for active, memory in permutations(full):
        for own, queue in permutations(empty):
            roles = dict(special, active=active, memory=memory, own=own, queue=queue)
            matched = [[i for i, rule in enumerate(rules) if matches(rule, expected, roles, variables)]
                       for expected in RULES]
            if all(len(indices) == 1 for indices in matched) and len({r[0] for r in matched}) == len(rules):
                return len(domain), roles
    raise Mismatch


MODES = ('active', 'own', 'queue')


def counter_net(processors):
    doc = ET.Element('pnml')
    net = ET.SubElement(doc, 'net', id='shared_memory_counters',
                       type='http://www.pnml.org/version-2009/grammar/ptnet')
    page = ET.SubElement(net, 'page', id='main')
    initial = dict(active=processors, own=0, queue=0, memory_base=processors-1, free=1)
    initial.update(('target_' + mode, 0) for mode in MODES)
    for name, tokens in initial.items():
        place = ET.SubElement(page, 'place', id=name)
        if tokens:
            ET.SubElement(ET.SubElement(place, 'initialMarking'), 'text').text = str(tokens)

    def rule(name, pre, post):
        ET.SubElement(page, 'transition', id=name)
        arcs = [(place, name, weight) for place, weight in Counter(pre).items()]
        arcs += [(name, place, weight) for place, weight in Counter(post).items()]
        for i, (source, target, weight) in enumerate(arcs):
            arc = ET.SubElement(page, 'arc', id=f'{name}_{i}', source=source, target=target)
            if weight != 1:
                ET.SubElement(ET.SubElement(arc, 'inscription'), 'text').text = str(weight)

    # While busy, the ordinary counters exclude the borrower and memory owner.
    # The owner keeps its own control state, with completion blocked until release.
    rule('ordinary_begin_own', ['active'], ['own'])
    rule('ordinary_end_own', ['own'], ['active'])
    rule('ordinary_request', ['active'], ['queue'])
    rule('target_begin_own', ['target_active'], ['target_own'])
    rule('target_request', ['target_active'], ['target_queue'])
    for mode in MODES:
        target = 'target_' + mode
        rule('begin_external_' + mode, ['free', 'queue', mode], [target])
        rule('end_external_' + mode, [target], ['free', 'active', mode])
    return ET.ElementTree(doc)


def quotient(root, properties):
    """Return equivalent token-count observations for the checked protocol."""
    try:
        processors, roles = roles_of(root)
        mapping = {roles[mode]: [mode, 'target_' + mode] for mode in MODES}
        mapping.update({roles['memory']: ['memory_base', 'free'], roles['bus']: ['free'],
                        roles['external']: ['target_' + mode for mode in MODES]})
        rewritten = ET.parse(properties)
        references = {p for p in rewritten.getroot().iter() if tag(p) == 'place'}
        for node in list(rewritten.getroot().iter()):
            require(tag(node) not in ('place-bound', 'is-fireable', 'transition', 'deadlock'))
            if tag(node) == 'tokens-count':
                terms = list(node)
                require(bool(terms))
                node[:] = []
                for place in terms:
                    name = (place.text or '').strip()
                    require(place in references and not len(place) and name in mapping)
                    references.remove(place)
                    for target in mapping[name]:
                        ET.SubElement(node, place.tag).text = target
        require(not references)
        return processors, counter_net(processors), rewritten, mapping
    except Mismatch:
        return None
