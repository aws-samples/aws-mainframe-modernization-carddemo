package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCosgn00cServiceRequest;
import com.client.core.dto.TargetCosgn00cServiceResponse;
import com.client.core.service.TargetCosgn00cServiceService;
import com.client.core.service.TargetCosgn00cServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCosgn00cServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_Cosgn00cService
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_cosgn00cservice")
@Tag(name = "TargetCosgn00cServiceController", description = "REST API Controller for target_Cosgn00cService")
public class TargetCosgn00cServiceController {

    private final TargetCosgn00cServiceService service;

    public TargetCosgn00cServiceController(TargetCosgn00cServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCosgn00cServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcosgn00cservice001")
    @Operation(summary = "Execute target_Cosgn00cService Transaction Processing", description = "Endpoint invoking TargetCosgn00cServiceService#executeTargetCosgn00cservice001 (Rule BR-TARGET_COSGN00CSERVICE-001)")
    public ResponseEntity<TargetCosgn00cServiceResponse> handleTargetCosgn00cservice001(@Valid @RequestBody(required = false) TargetCosgn00cServiceRequest request) {
        log.info("REST POST /api/v1/core/target_cosgn00cservice/targetcosgn00cservice001 invoked");
        TargetCosgn00cServiceResponse result = service.executeTargetCosgn00cservice001(request);
        return ResponseEntity.ok(result);
    }
}
